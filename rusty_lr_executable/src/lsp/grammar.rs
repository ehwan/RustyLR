use proc_macro2::{Spacing, TokenStream, TokenTree};
use rusty_lr_parser::grammar::Grammar;
use rusty_lr_parser::{
    AllowTarget, GrammarArgs, IdentOrLiteral, Located, PatternArgs, PrecDPrecArgs, RuleLineArgs,
    TerminalSet, TerminalSetItem,
};
use std::collections::{HashMap, HashSet};
use std::ops::Range;
use std::str::FromStr;

/// Only a top-level pair of percent signs separates the grammar. Keep its
/// absolute span for edits and diagnostics, even if the prelude contains "%%".
pub(super) fn split_stream(input: TokenStream) -> Result<(Range<usize>, TokenStream), ()> {
    let mut tokens = input.into_iter().peekable();
    while let Some(token) = tokens.next() {
        if let TokenTree::Punct(first) = token
            && first.as_char() == '%'
            && first.spacing() == Spacing::Joint
            && let Some(TokenTree::Punct(second)) = tokens.peek()
            && second.as_char() == '%'
            && second.spacing() == Spacing::Alone
        {
            let separator = first.span().byte_range().start..second.span().byte_range().end;
            tokens.next();
            return Ok((separator, tokens.collect()));
        }
    }
    Err(())
}

pub(super) fn parse_with_separator(content: &str) -> Result<(Range<usize>, GrammarArgs), ()> {
    let tokens = TokenStream::from_str(content).map_err(|_| ())?;
    let (separator, grammar) = split_stream(tokens)?;
    Ok((separator, Grammar::parse_args(grammar).map_err(|_| ())?))
}

// Count the actual foreground entry points, including speculative parses.
// Each test runs requests on its own thread, independent of diagnostics.
#[cfg(test)]
thread_local! {
    pub(super) static REQUEST_PARSES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    pub(super) static REQUEST_RESOLUTIONS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

pub(super) fn parse_args(content: &str) -> Result<GrammarArgs, ()> {
    #[cfg(test)]
    REQUEST_PARSES.set(REQUEST_PARSES.get() + 1);
    parse_with_separator(content).map(|(_, args)| args)
}

/// Type resolution assumes a token type exists. Keep other partially
/// entered directives usable for editing, even before full validation.
pub(super) fn resolve_grammar(args: &GrammarArgs) -> Option<Grammar> {
    if args.token_typename.is_empty() {
        return None;
    }
    #[cfg(test)]
    REQUEST_RESOLUTIONS.set(REQUEST_RESOLUTIONS.get() + 1);
    Grammar::from_grammar_args(args.clone()).ok()
}

/// Owned facts from one parse. Keep byte offsets until a request needs UTF-16
/// positions. Never retain a token stream or span across requests.
#[derive(Default)]
pub(super) struct SymbolIndex {
    pub valid_args: bool,
    definitions: Vec<Option<Range<usize>>>,
    occurrences: Vec<Occurrence>,
    pub terminals: HashSet<String>,
    pub nonterminals: HashSet<String>,
    pub patterns: PatternSpans,
    pub outline: Vec<super::document_symbol::Declaration>,
    pub rename: RenameInfo,
}

#[derive(Default)]
pub(super) struct RenameInfo {
    pub complete: bool,
    pub unresolved: HashSet<String>,
    // Identifier byte offset -> start of the pattern that binds it.
    pub bindings: HashMap<usize, usize>,
    pub prec_bindings: HashMap<String, HashSet<String>>,
}

#[derive(Default)]
pub(super) struct PatternSpans {
    pub counts: HashSet<usize>,
    pub trailing: HashSet<usize>,
}

struct Occurrence {
    range: Range<usize>,
    symbol: usize,
    // Local bindings and diagnostic names allow jumping to a namesake,
    // but are neither reference targets nor references.
    lookup_only: bool,
}

impl SymbolIndex {
    pub fn new(args: &GrammarArgs, text: &str) -> Self {
        let mut index = Self {
            outline: super::document_symbol::collect(args, text),
            ..Self::default()
        };
        let mut symbols = HashMap::new();
        // The first declaration wins, with rules before tokens and precedence
        // last. The recovery symbol can be referenced without a declaration.
        let rules = args.rules.iter().map(|r| &r.name);
        let terminals = args.terminals.iter().map(|(t, _)| t);
        let precedence = args.precedences.iter().flat_map(|(_, _, items)| items);
        index
            .nonterminals
            .extend(rules.clone().map(|r| r.value().clone()));
        index
            .terminals
            .extend(terminals.clone().map(|t| t.value().clone()));
        index
            .terminals
            .extend(precedence.clone().map(ToString::to_string));
        let precedence = precedence.filter_map(|item| match item {
            IdentOrLiteral::Ident(ident) => Some(ident),
            _ => None,
        });
        // For complete grammars the first IDs are exactly the providers
        // of $name substitutions. Precedence-only names have no Rust body.
        let providers = args.rules.len() + args.terminals.len();
        for ident in rules.chain(terminals).chain(precedence.clone()) {
            let id = symbols.len();
            symbols
                .entry(ident.value().as_str())
                .or_insert((id, Some(ident.location())));
        }
        // Navigation can tolerate recovered input and ambiguous names.
        // Renaming needs an unambiguous declaration for every reference.
        let mut seen = HashSet::new();
        index.valid_args =
            args.error_recovered.is_empty() && Grammar::arg_check_error(args).is_ok();
        index.rename.complete = index.valid_args
            && index.nonterminals.is_disjoint(&index.terminals)
            && precedence.clone().all(|item| seen.insert(item.value()));
        let id = symbols.len();
        symbols.entry("error").or_insert((id, None));
        index.definitions.resize(symbols.len(), None);

        // Preserve AST traversal order in Find References, including across
        // multiple declarations and nested patterns.
        let mut missing_span = false;
        let mut record = |ident: &Located<String>, lookup_only| {
            if let Some(&(symbol, definition)) = symbols.get(ident.value().as_str()) {
                let Some(range) = args.span_manager.get_byterange(&ident.location()) else {
                    missing_span = true;
                    return;
                };
                // Resolve each declaration span only once.
                if definition == Some(ident.location()) {
                    index.definitions[symbol] = Some(range.clone());
                }
                index.occurrences.push(Occurrence {
                    range,
                    symbol,
                    lookup_only,
                });
            } else if !lookup_only {
                index.rename.unresolved.insert(ident.value().clone());
            }
        };
        for (target, _) in &args.merges {
            record(target, false);
        }
        for start in &args.start_rule_name {
            record(start, false);
        }
        for (terminal, _) in &args.terminals {
            record(terminal, false);
        }
        for ident in precedence {
            record(ident, false);
        }
        for (name, target) in &args.allowed_diagnostics {
            record(name, true);
            match target {
                Some(AllowTarget::Ident(ident)) => record(ident, false),
                Some(AllowTarget::TerminalSet(set)) => record_set(set, &mut record),
                _ => {}
            }
        }
        let mut stack = Vec::new();
        for rule in &args.rules {
            record(&rule.name, false);
            for production in &rule.rule_lines {
                for (binding, pattern) in &production.tokens {
                    if let Some(binding) = binding {
                        record(binding, true);
                    } else if production.reduce_action.is_some()
                        && let Some(implicit) = implicit_binding(pattern)
                    {
                        // Preserve the binding on the entire pattern, including
                        // a surrounding group or $sep, rather than its child.
                        if let (Some(name), Some(whole)) = (
                            args.span_manager.get_byterange(&implicit.location()),
                            args.span_manager.get_byterange(&pattern.location()),
                        ) {
                            index.rename.bindings.insert(name.start, whole.start);
                        } else {
                            index.rename.complete = false;
                        }
                    }
                    index
                        .patterns
                        .collect(args, pattern, &mut stack, &mut record);
                }
                for prec in &production.precs {
                    if let PrecDPrecArgs::Prec(IdentOrLiteral::Ident(ident)) = prec
                        && global_precedence(production, ident, &mut index.rename.prec_bindings)
                    {
                        record(ident, false);
                    }
                }
            }
        }

        index.rename.complete &= !missing_span;
        visit_substitutions(args, |_, name, range| {
            if super::rename::builtin(&name) {
                return;
            }
            if let Some(&(symbol, _)) = symbols.get(name.as_str())
                && symbol < providers
            {
                index.occurrences.push(Occurrence {
                    range,
                    symbol,
                    lookup_only: false,
                });
            } else {
                // The generator passes unknown $names through to Rust.
                index.rename.unresolved.insert(name);
            }
        });
        index.occurrences.shrink_to_fit();
        index
    }

    pub fn definition(&self, offset: usize) -> Option<Range<usize>> {
        let clicked = self
            .occurrences
            .iter()
            .find(|o| o.range.contains(&offset))?;
        self.definitions[clicked.symbol].clone()
    }

    pub fn references(
        &self,
        offset: usize,
    ) -> Option<(Range<usize>, impl Iterator<Item = Range<usize>>)> {
        let clicked = self
            .occurrences
            .iter()
            .find(|o| !o.lookup_only && o.range.contains(&offset))?;
        Some((
            clicked.range.clone(),
            self.occurrences
                .iter()
                .filter(move |o| !o.lookup_only && o.symbol == clicked.symbol)
                .map(|o| o.range.clone()),
        ))
    }
}

impl PatternSpans {
    /// Record nested identifiers and contextual syntax in the same walk.
    fn collect<'a>(
        &mut self,
        args: &GrammarArgs,
        pattern: &'a PatternArgs,
        stack: &mut Vec<&'a PatternArgs>,
        record: &mut impl FnMut(&Located<String>, bool),
    ) {
        stack.push(pattern);
        while let Some(pattern) = stack.pop() {
            match pattern {
                PatternArgs::Ident(ident) => record(ident, false),
                PatternArgs::TerminalSet(set) => record_set(set, record),
                PatternArgs::Counted { op_location, .. } => {
                    if let Some(range) = args.span_manager.get_byterange(op_location) {
                        self.counts.insert(range.start);
                    }
                }
                PatternArgs::Sep {
                    trailing: Some(location),
                    ..
                } => {
                    if let Some(range) = args.span_manager.get_byterange(location) {
                        self.trailing.insert(range.start);
                    }
                }
                _ => {}
            }
            stack.extend(super::hover::pattern_children(pattern).into_iter().rev());
        }
    }
}

fn record_set(set: &TerminalSet, record: &mut impl FnMut(&Located<String>, bool)) {
    for item in &set.items {
        match item {
            TerminalSetItem::Terminal(ident) => record(ident, false),
            TerminalSetItem::Range(first, last) => {
                record(first, false);
                record(last, false);
            }
            _ => {}
        }
    }
}

/// %prec resolves the first matching binding before global precedence.
/// Keep an explicit alias local. Record both ways a rename could change
/// that resolution, including an earlier implicit binding hiding the alias.
fn global_precedence(
    production: &RuleLineArgs,
    ident: &Located<String>,
    conflicts: &mut HashMap<String, HashSet<String>>,
) -> bool {
    let local = production.tokens.iter().find(|(binding, pattern)| {
        binding.as_ref().or_else(|| implicit_binding(pattern)) == Some(ident)
    });
    if matches!(local, Some((Some(_), _))) {
        for (binding, pattern) in &production.tokens {
            if binding.as_ref() == Some(ident) {
                break;
            }
            if binding.is_none()
                && let Some(implicit) = implicit_binding(pattern)
            {
                conflicts
                    .entry(implicit.value().clone())
                    .or_default()
                    .insert(ident.value().clone());
            }
        }
        false
    } else {
        for (binding, _) in &production.tokens {
            if let Some(binding) = binding {
                conflicts
                    .entry(ident.value().clone())
                    .or_default()
                    .insert(binding.value().clone());
            }
        }
        true
    }
}

/// Follow the value name propagated by Pattern::to_token. A singleton
/// parenthesized pattern is flattened before bindings are assigned.
fn implicit_binding(mut pattern: &PatternArgs) -> Option<&Located<String>> {
    loop {
        pattern = match pattern {
            PatternArgs::Ident(ident) => return Some(ident),
            PatternArgs::Plus { base, .. }
            | PatternArgs::Star { base, .. }
            | PatternArgs::Counted { base, .. }
            | PatternArgs::Question { base, .. }
            | PatternArgs::Exclamation { base, .. }
            | PatternArgs::Sep { base, .. } => base,
            PatternArgs::Group { alternatives, .. }
                if alternatives.len() == 1 && alternatives[0].len() == 1 =>
            {
                &alternatives[0][0]
            }
            _ => return None,
        };
    }
}

// Only Rust fragments undergo $name expansion. A provider owns its
// substitutions, while reduce and merge actions only consume them.
pub(super) fn visit_substitutions(
    args: &GrammarArgs,
    mut visit: impl FnMut(Option<&str>, String, Range<usize>),
) {
    let mut scan = |owner: Option<&str>, body: &TokenStream| {
        substitutions(body.clone(), &mut |name, range| visit(owner, name, range));
    };
    for (owner, definitions) in [
        ("moduleprefix", &args.module_prefix),
        ("tokentype", &args.token_typename),
        ("userdata", &args.userdata_typename),
        ("errortype", &args.error_typename),
        ("location", &args.location_typename),
    ] {
        for (_, body) in definitions {
            scan(Some(owner), body);
        }
    }
    for (name, body) in &args.terminals {
        scan(Some(name.value()), body);
    }
    for (_, action) in &args.merges {
        if let Some(body) = action {
            scan(None, body);
        }
    }
    for rule in &args.rules {
        if let Some(body) = &rule.typename {
            scan(Some(rule.name.value()), body);
        }
        for line in &rule.rule_lines {
            if let Some(body) = &line.reduce_action {
                scan(None, body);
            }
        }
    }
}

fn substitutions(stream: TokenStream, record: &mut impl FnMut(String, Range<usize>)) {
    let mut dollar = false;
    for token in stream {
        match &token {
            TokenTree::Ident(ident) if dollar => {
                record(ident.to_string(), ident.span().byte_range())
            }
            TokenTree::Group(group) => substitutions(group.stream(), record),
            _ => {}
        }
        dollar = matches!(token, TokenTree::Punct(p) if p.as_char() == '$');
    }
}

/// The compiler suggests a spelling before all providers have been resolved.
/// Check the proposed edge against the whole document, including providers
/// resolved later. Action bodies are consumers only and cannot form a cycle.
#[derive(Default)]
pub(super) struct SubstitutionDependencies {
    edges: HashMap<String, Vec<String>>,
    // The warning covers '$' and the identifier. Both spans end at the same byte.
    owners: HashMap<usize, Option<String>>,
}

impl SubstitutionDependencies {
    pub fn new(args: &GrammarArgs, unresolved: &HashSet<String>) -> Self {
        let mut deps = Self::default();
        if unresolved.is_empty() {
            return deps;
        }
        visit_substitutions(args, |owner, name, range| {
            if unresolved.contains(&name) {
                deps.owners.insert(range.end, owner.map(str::to_owned));
            } else if let Some(owner) = owner {
                deps.edges.entry(owner.to_owned()).or_default().push(name);
            }
        });
        // The default error and location types use the runtime crate path.
        for (owner, definitions) in [
            ("errortype", &args.error_typename),
            ("location", &args.location_typename),
        ] {
            if definitions.is_empty() {
                deps.edges.insert(owner.into(), vec!["moduleprefix".into()]);
            }
        }
        deps
    }

    fn reaches(&self, from: &str, target: &str) -> bool {
        let mut pending = vec![from];
        let mut seen = HashSet::new();
        while let Some(name) = pending.pop() {
            let name = if name == "error" { "errortype" } else { name };
            if name == target {
                return true;
            }
            if seen.insert(name)
                && let Some(next) = self.edges.get(name)
            {
                pending.extend(next.iter().map(String::as_str));
            }
        }
        false
    }

    pub fn can_replace(&self, end: usize, candidate: &str) -> bool {
        match self.owners.get(&end) {
            None => false,
            Some(None) => true,
            Some(Some(owner)) => {
                !self.reaches(candidate, owner)
                    && !(self.reaches("tokentype", owner) && self.reaches(candidate, "allocator"))
            }
        }
    }
}
