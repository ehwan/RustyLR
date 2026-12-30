//! Reverse lookup for a single position in a verified CLI output file.

use proc_macro2::{Group, Ident, LineColumn, Span, TokenStream, TokenTree};
use rusty_lr_buildscript::output::Output;
use syn::visit::Visit;

pub(super) fn position(value: &str) -> Result<LineColumn, &'static str> {
    let invalid = "expected one-based LINE:COLUMN";
    let (line, column) = value.split_once(':').ok_or(invalid)?;
    let positive = |s: &str| s.parse::<usize>().ok().filter(|&n| n > 0).ok_or(invalid);
    Ok(LineColumn {
        line: positive(line)?,
        column: positive(column)? - 1,
    })
}

// Macro arguments are opaque. An expansion diagnostic can point to an
// invocation rather than the offending token.
struct Target {
    at: LineColumn,
    span: Option<Span>,
}

impl Visit<'_> for Target {
    fn visit_macro(&mut self, _: &syn::Macro) {}
    fn visit_attribute(&mut self, _: &syn::Attribute) {}
    // The compiler points at the apostrophe of a lifetime.
    fn visit_lifetime(&mut self, _: &syn::Lifetime) {}

    fn visit_ident(&mut self, ident: &Ident) {
        if ident.span().start() == self.at {
            self.span = Some(ident.span());
        }
    }

    fn visit_lit(&mut self, lit: &syn::Lit) {
        if lit.span().start() == self.at {
            self.span = Some(lit.span());
        }
    }
}

// Count only tokens with the requested spelling. The formatter may
// insert punctuation, and different actions may contain identical code.
fn occurrence(stream: TokenStream, text: &str, at: LineColumn, skip: &mut usize) -> bool {
    for token in stream {
        match token {
            TokenTree::Group(g) => {
                if occurrence(g.stream(), text, at, skip) {
                    return true;
                }
            }
            TokenTree::Punct(_) => {}
            t if t.to_string() == text => {
                if t.span().start() == at {
                    return true;
                }
                *skip += 1;
            }
            _ => {}
        }
    }
    false
}

struct Probe<'a> {
    text: &'a str,
    skip: usize,
    origin: Option<Span>,
}

impl Probe<'_> {
    fn mark(&mut self, stream: TokenStream) -> TokenStream {
        stream
            .into_iter()
            .map(|token| {
                if self.origin.is_some() {
                    return token;
                }
                match token {
                    TokenTree::Group(g) => Group::new(g.delimiter(), self.mark(g.stream())).into(),
                    TokenTree::Punct(_) => token,
                    _ if token.to_string() != self.text => token,
                    _ if self.skip > 0 => {
                        self.skip -= 1;
                        token
                    }
                    _ => {
                        self.origin = Some(token.span());
                        Ident::new(&self.marker(), token.span()).into()
                    }
                }
            })
            .collect()
    }

    // Match the width to avoid changing line breaks.
    fn marker(&self) -> String {
        let ch = if self.text.starts_with('x') { "y" } else { "x" };
        ch.repeat(self.text.len())
    }
}

pub(super) fn lookup(
    out: &Output,
    module: &str,
    code: &str,
    raw: bool,
    mut at: LineColumn,
) -> Option<LineColumn> {
    // Skip user code and debug comments, even if they contain the same text.
    let prefix = &module[..module.rfind(code)?];
    at.line = at
        .line
        .checked_sub(prefix.bytes().filter(|&b| b == b'\n').count())?;
    let rendered: TokenStream = code.parse().ok()?;
    let mut target = Target { at, span: None };
    target.visit_file(&syn::parse2(rendered.clone()).ok()?);
    let range = target.span?.byte_range();
    let text = code.get(range.clone())?;
    let mut probe = Probe {
        text,
        skip: 0,
        origin: None,
    };
    if !occurrence(rendered, text, at, &mut probe.skip) {
        return None;
    }

    // An occurrence only suggests a candidate. Change just that token in
    // memory and require the renderer to reproduce every other byte.
    let marked = probe.mark(out.generated_stream.clone());
    let origin = probe.origin?;
    // A synthetic token may have a plausible offset in a different source.
    // Span::join succeeds only within the same proc_macro2 source file.
    out.grammar.span_manager.spans.first()?.join(origin)?;
    if origin.source_text()? != text {
        return None;
    }
    let actual = if raw {
        marked.to_string()
    } else {
        prettyplease::unparse(&syn::parse2(marked).ok()?)
    };
    let mut expected = code.to_owned();
    expected.replace_range(range, &probe.marker());
    (actual == expected).then(|| origin.start())
}
