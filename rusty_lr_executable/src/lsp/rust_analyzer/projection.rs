//! A Rust module for the editor. Each action has the inputs and expected
//! result of its production *before* optimization. This keeps even discarded
//! actions editable and avoids building LR tables on each keystroke.
use super::super::{grammar, hover, position::Source};
use lsp_types::{Position, Range};
use proc_macro2::{TokenStream, TokenTree};
use rusty_lr_core::Symbol;
use rusty_lr_parser::{GrammarArgs, grammar::Grammar};
use std::ops::Range as Bytes;

#[derive(Clone)]
struct Segment {
    original: Bytes<usize>,
    rust: Bytes<usize>,
    // A binding declaration is a jump target, but the corresponding grammar
    // pattern is still handled by RustyLR for queries and edits.
    binding: bool,
}

pub(super) struct Projection {
    pub rust: Source,
    segments: Vec<Segment>,
    parent_end: Option<usize>,
}

#[derive(Default)]
struct Module {
    text: String,
    segments: Vec<Segment>,
}

impl Module {
    fn copy(&mut self, src: &str, original: Bytes<usize>, binding: bool) {
        let start = self.text.len();
        self.text.push_str(&src[original.clone()]);
        self.segments.push(Segment {
            original,
            rust: start..self.text.len(),
            binding,
        });
    }

    fn actions(&mut self, src: &str, args: &GrammarArgs, grammar: &Grammar) {
        let provider = |name| hover::resolve_provider_type_name(args, name).unwrap_or_default();
        let prefix = provider("moduleprefix");
        let error = provider("errortype");
        let location = &grammar.location_typename;
        self.text.push_str(&format!(
            "\n#[allow(unused_imports)] use {prefix}::__prelude::*;\n"
        ));

        for rule in &args.rules {
            let Some(&lhs) = grammar.nonterminals_index.get(rule.name.value()) else {
                continue;
            };
            let nt = &grammar.nonterminals[lhs];
            let result = nt
                .ruletype
                .as_ref()
                .map_or_else(|| "()".into(), ToString::to_string);
            let mut productions = nt.rules.iter();
            for line in &rule.rule_lines {
                // The parser may have combined several declarations of
                // this symbol. Match the exact separator, in source order.
                let Some(body) = &line.reduce_action else {
                    continue;
                };
                let Some(TokenTree::Group(group)) = body.clone().into_iter().next() else {
                    continue;
                };
                let Some(resolved) =
                    productions.find(|r| r.separator_location == line.separator_location)
                else {
                    continue;
                };
                let range = group.span().byte_range();
                let mut names = Vec::new();
                let mut replacements = Vec::new();
                let offset = range.start;
                self.text.push_str(&format!(
                    "\n#[allow(unused, non_snake_case)] fn __rustylr_action_{offset}<__RustyLRAllocator: {prefix}::__prelude::Allocator + Copy>(allocator: __RustyLRAllocator, __rustylr_loc0: &{location},"
                ));
                for (i, token) in resolved.tokens.iter().enumerate() {
                    let name = token.mapto.as_ref().map(|id| id.value().as_str());
                    names.push(name);
                    let ty = match token.symbol {
                        Symbol::Terminal(t) if t.is_term() => Some(grammar.token_type()),
                        Symbol::NonTerminal(n) => grammar.nonterminals[n].ruletype.as_ref(),
                        _ => None,
                    };
                    let k = i + 1;
                    self.text
                        .push_str(&format!("mut __rustylr_loc{k}: {location},"));
                    let Some(ty) = ty else { continue };
                    self.text.push_str("mut ");
                    // The resolver already assigned distinct internal names
                    // to shadowed bindings, including raw identifier aliases.
                    if let Some(id) = &token.mapto
                        && id.value() != "_"
                        && let Some(span) = grammar.span_manager.get_byterange(&id.location())
                        && src.get(span.clone()) == Some(id.value().as_str())
                    {
                        self.copy(src, span, true);
                    } else if let Some(name) = name.filter(|n| *n != "_") {
                        self.text.push_str(name);
                    } else {
                        self.text.push_str(&format!("__rustylr_arg{k}"));
                    }
                    self.text.push_str(&format!(": {ty},"));
                }
                self.text.push_str(&format!(
                    ") -> ::core::result::Result<{result}, {error}> {{ Ok("
                ));
                // Substitutions must be lexed. A string, comment or raw
                // identifier containing '$1' must survive byte for byte.
                substitutions(group.stream(), &mut replacements, &|sigil, key| {
                    if sigil == '@' {
                        let index = match key {
                            "$" | "0" => 0,
                            _ => key.parse::<usize>().ok().or_else(|| {
                                names.iter().rposition(|n| *n == Some(key)).map(|i| i + 1)
                            })?,
                        };
                        return Some(format!("__rustylr_loc{index}"));
                    }
                    if let Ok(k) = key.parse::<usize>() {
                        let name = *names.get(k.checked_sub(1)?)?;
                        return Some(
                            name.filter(|n| *n != "_")
                                .map_or_else(|| format!("__rustylr_arg{k}"), str::to_owned),
                        );
                    }
                    if key == "allocator" {
                        return Some("__RustyLRAllocator".into());
                    }
                    if let Some((ty, _)) = grammar.nonterminal_type(key) {
                        return Some(ty.map_or_else(|| "()".into(), ToString::to_string));
                    }
                    hover::resolve_provider_type_name(args, key)
                });
                let mut cursor = range.start;
                for (span, text) in replacements {
                    self.copy(src, cursor..span.start, false);
                    self.text.push_str(&text);
                    cursor = span.end;
                }
                self.copy(src, cursor..range.end, false);
                self.text.push_str(") }\n");
            }
        }
    }
}

fn substitutions(
    stream: TokenStream,
    edits: &mut Vec<(Bytes<usize>, String)>,
    replace: &impl Fn(char, &str) -> Option<String>,
) {
    let mut tokens = stream.into_iter().peekable();
    while let Some(t) = tokens.next() {
        match t {
            TokenTree::Group(g) => substitutions(g.stream(), edits, replace),
            TokenTree::Punct(p) if matches!(p.as_char(), '$' | '@') => {
                if let Some(next) = tokens.peek()
                    && let Some(text) = replace(p.as_char(), &next.to_string())
                {
                    edits.push((
                        p.span().byte_range().start..next.span().byte_range().end,
                        text,
                    ));
                    tokens.next();
                }
            }
            _ => {}
        }
    }
}

impl Projection {
    pub fn new(src: &str) -> Option<Self> {
        let stream = match src.parse::<TokenStream>() {
            Ok(tokens) => tokens,
            Err(err) => {
                // A missing ')' before '}' makes proc_macro2 reject the entire
                // file. Lexing the prefix identifies the unmatched opener even
                // around comments, strings and nested calls. Mask it only for
                // grammar analysis and project the user's unmodified Rust.
                let end = err.span().byte_range().start;
                let open = if src.as_bytes().get(end) == Some(&b'}') {
                    src.get(..end)?
                        .parse::<TokenStream>()
                        .err()?
                        .span()
                        .byte_range()
                        .start
                } else {
                    end
                };
                if !matches!(src.as_bytes().get(open), Some(b'(' | b'[')) {
                    return None;
                }
                let mut masked = src.to_owned();
                masked.replace_range(open..open + 1, " ");
                masked.parse().ok()?
            }
        };
        let (sep, rest) = grammar::split_stream(stream).ok()?;
        let mut module = Module::default();
        module.copy(src, 0..sep.start, false);
        if let Ok(args) = Grammar::parse_args(rest)
            && let Some(grammar) = grammar::resolve_grammar(&args)
        {
            module.actions(src, &args, &grammar);
        }
        Some(Self {
            rust: Source::new(module.text),
            segments: module.segments,
            parent_end: None,
        })
    }

    // Keep real parent locations unchanged. Only the appended module and
    // its generated wrappers are private to this rust-analyzer connection.
    pub fn embed(&mut self, parent: &str) {
        // Pick a name absent from the parent, even if it already declares
        // an item with the editor's prefix. Scan the file only once.
        const PREFIX: &str = "__rustylr_editor";
        let suffix = parent
            .match_indices(PREFIX)
            .map(|(i, _)| {
                parent[i + PREFIX.len()..]
                    .bytes()
                    .take_while(|b| *b == b'_')
                    .count()
                    + 1
            })
            .max()
            .unwrap_or(0);
        let name = format!("{PREFIX}{}", "_".repeat(suffix));
        let mut text = format!("{parent}\nmod {name} {{\n");
        for segment in &mut self.segments {
            segment.rust.start += text.len();
            segment.rust.end += text.len();
        }
        text.push_str(self.rust.text());
        text.push_str("\n}\n");
        self.parent_end = Some(parent.len());
        self.rust = Source::new(text);
    }

    pub fn in_parent(&self, range: Range) -> bool {
        self.parent_end
            .is_some_and(|end| range.start <= range.end && range.end <= self.rust.position(end))
    }

    pub fn has_rust(&self) -> bool {
        self.segments
            .iter()
            .any(|s| !self.rust.text()[s.rust.clone()].trim().is_empty())
    }

    pub fn position(&self, source: &Source, position: Position) -> Option<Position> {
        let i = source.offset(position);
        let segment = self
            .segments
            .iter()
            .find(|s| !s.binding && s.original.contains(&i))?;
        Some(
            self.rust
                .position(segment.rust.start + (i - segment.original.start)),
        )
    }

    pub fn range(&self, source: &Source, range: Range, definition: bool) -> Option<Range> {
        let a = self.rust.offset(range.start);
        let b = self.rust.offset(range.end);
        if a > b || self.rust.position(a) != range.start || self.rust.position(b) != range.end {
            return None;
        }
        let s = self
            .segments
            .iter()
            .find(|s| (definition || !s.binding) && s.rust.start <= a && b <= s.rust.end)?;
        let start = s.original.start + (a - s.rust.start);
        Some(source.range(start..start + (b - a)))
    }
}
