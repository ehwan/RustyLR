//! Owned information shared by hover, completion, inlay hints and refactorings.
//! Resolve source locations while the parser's span manager is live. Keep
//! pattern structure for type and binding queries, but no Rust token streams,
//! parser state, or rendered responses indexed by cursor position.

use proc_macro2::{Delimiter, TokenStream, TokenTree};
use rusty_lr_parser::grammar::Grammar;
use rusty_lr_parser::terminal_info::TerminalName;
use rusty_lr_parser::{GrammarArgs, Located, PatternArgs, RuleDefArgs, SpanManager};
use std::collections::{HashMap, HashSet};
use std::ops::Range;

use super::explicit_type::Placeholder;
use super::grammar;
use super::hover;

mod first_follow;
use first_follow::FirstFollow;

pub(super) struct Analysis {
    pub terminals: Vec<(Declaration, String)>,
    pub starts: Vec<Declaration>,
    pub rules: Vec<Rule>,
    pub placeholders: Vec<Placeholder>,
    pub merges: Vec<Merge>,
    pub precedences: Vec<(&'static str, Vec<String>)>,
    pub eof_targets: Vec<(String, Range<usize>)>,
    pub token_types: Vec<Range<usize>>,
    pub actions: hover::ActionTypes,
    pub types: Option<Types>,
    first_follow: Option<Box<FirstFollow>>,
}

pub(super) struct Declaration {
    pub name: String,
    pub range: Range<usize>,
}

pub(super) struct Rule {
    pub declaration: Declaration,
    pub rule_lines: Vec<Production>,
}

pub(super) struct Production {
    pub range: Range<usize>,
    pub action: Option<Range<usize>>,
    pub braces: Option<Range<usize>>,
    pub tokens: Vec<Pattern>,
}

pub(super) struct Pattern {
    pub binding: Option<String>,
    pub binding_start: usize,
    pub range: Range<usize>,
    // PatternArgs owns its strings and integer locations. Only the byte
    // range above is used for positions after the request.
    pub pattern: PatternArgs,
}

pub(super) struct Merge {
    pub range: Range<usize>,
    pub start: Option<usize>,
    value_type: Option<String>,
}

pub(super) struct Types {
    pub token: String,
    pub boxed: bool,
    pub terminals: HashSet<String>,
    nonterminals: HashMap<String, (Option<String>, bool)>,
    action_locals: Vec<Range<usize>>,
}

impl Types {
    fn new(args: &GrammarArgs, grammar: &Grammar) -> Self {
        let mut action_locals: Vec<_> = grammar
            .action_local_spans()
            .map(|span| span.byte_range())
            .filter(|r| !r.is_empty())
            .collect();
        action_locals.sort_unstable_by_key(|r| r.start);
        Self {
            action_locals,
            token: grammar.token_type().to_string(),
            boxed: grammar.token_type_boxed(),
            terminals: grammar
                .terminals_index
                .keys()
                .filter_map(|name| match name {
                    TerminalName::Ident(name) => Some(name.clone()),
                    _ => None,
                })
                .collect(),
            nonterminals: args
                .rules
                .iter()
                .filter_map(|rule| {
                    let name = rule.name.value();
                    let (ty, boxed) = grammar.nonterminal_type(name)?;
                    Some((name.clone(), (ty.map(ToString::to_string), boxed)))
                })
                .collect(),
        }
    }

    pub fn nonterminal_type(&self, name: &str) -> Option<(Option<&str>, bool)> {
        let (ty, boxed) = self.nonterminals.get(name)?;
        Some((ty.as_deref(), *boxed))
    }
}

impl Analysis {
    // A local can shadow a grammar value while @name and $1 still refer
    // to the production. Only hide the actual Rust identifier under the cursor.
    pub fn action_local(&self, offset: usize) -> Option<Range<usize>> {
        let locals = &self.types.as_ref()?.action_locals;
        let i = locals.partition_point(|r| r.start <= offset);
        let r = locals.get(i.checked_sub(1)?)?;
        (offset <= r.end).then(|| r.clone())
    }

    pub fn new(args: GrammarArgs, content: &str, collect_sets: bool) -> Self {
        let grammar = grammar::resolve_grammar(&args);
        let types = grammar.as_ref().map(|g| Types::new(&args, g));
        // Only retain expanded productions when requested and validated.
        // Partial grammars can still offer types.
        let first_follow = grammar
            .filter(|_| collect_sets)
            .and_then(FirstFollow::new)
            .map(Box::new);
        let actions = hover::ActionTypes::new(&args);
        // An explicit merge can still offer bindings on a partial grammar.
        // Index the first declaration once even when many rules have merges.
        let mut declarations = HashMap::new();
        if !args.merges.is_empty() {
            for rule in &args.rules {
                declarations
                    .entry(rule.name.value())
                    .or_insert(rule.typename.as_ref());
            }
        }
        let merges =
            args.merges
                .iter()
                .filter_map(|(name, action)| {
                    let stream = action.as_ref()?;
                    Some(Merge {
                        range: token_stream_range(stream)?,
                        start: first_group(stream).map(|group| group.span().byte_range().start),
                        value_type: declarations.get(name.value()).copied().flatten().map(
                            |stream| {
                                hover::merge_value_type(&args, types.as_ref(), name.value(), stream)
                            },
                        ),
                    })
                })
                .collect();
        let placeholders = Placeholder::collect(&args, content);
        let spans = &args.span_manager;
        let rules = args
            .rules
            .into_iter()
            .map(|rule| Rule::new(rule, spans, content))
            .collect();
        let precedences = args
            .precedences
            .into_iter()
            .map(|(_, assoc, items)| {
                use rusty_lr_core::production::Associativity;
                let directive = match assoc {
                    Some(Associativity::Left) => "%left",
                    Some(Associativity::Right) => "%right",
                    None => "%precedence",
                };
                (directive, items.iter().map(ToString::to_string).collect())
            })
            .collect();
        let eof_targets = args
            .allowed_diagnostics
            .into_iter()
            .filter_map(|(name, target)| {
                let range = spans.get_byterange(&target?.location())?;
                (content.get(range.clone()) == Some("$")).then(|| (name.into_value(), range))
            })
            .collect();
        Self {
            rules,
            placeholders,
            actions,
            types,
            first_follow,
            merges,
            precedences,
            eof_targets,
            terminals: args
                .terminals
                .into_iter()
                .map(|(name, body)| (Declaration::new(name, spans), body.to_string()))
                .collect(),
            starts: args
                .start_rule_name
                .into_iter()
                .map(|name| Declaration::new(name, spans))
                .collect(),
            token_types: args
                .token_typename
                .iter()
                .filter_map(|(_, ty)| token_stream_range(ty))
                .collect(),
        }
    }

    pub fn grammar_sets(&self, name: &str) -> &str {
        self.first_follow
            .as_ref()
            .and_then(|sets| sets.describe(name))
            .unwrap_or_default()
    }

    pub fn merge_bindings_at(
        &self,
        offset: usize,
    ) -> Option<impl Iterator<Item = (&'static str, &str)>> {
        let merge = self
            .merges
            .iter()
            .find(|merge| merge.range.contains(&offset))?;
        let values = merge
            .value_type
            .as_deref()
            .into_iter()
            .flat_map(|ty| [("lhs", ty), ("rhs", ty)]);
        Some(
            values.chain(
                self.actions
                    .merge
                    .iter()
                    .map(|(label, ty)| (*label, ty.as_str())),
            ),
        )
    }
}

impl Declaration {
    fn new(ident: Located<String>, spans: &SpanManager) -> Self {
        Self {
            range: spans.get_byterange(&ident.location()).unwrap_or_default(),
            name: ident.into_value(),
        }
    }
}

impl Rule {
    fn new(rule: RuleDefArgs, spans: &SpanManager, content: &str) -> Self {
        let declaration = Declaration::new(rule.name, spans);
        let mut lines = rule.rule_lines.into_iter().peekable();
        let mut rule_lines = Vec::with_capacity(lines.len());
        while let Some(line) = lines.next() {
            let tokens: Vec<_> = line
                .tokens
                .into_iter()
                .map(|(binding, pattern)| {
                    let range = spans.get_byterange(&pattern.location()).unwrap_or_default();
                    let binding_start = binding
                        .as_ref()
                        .and_then(|name| spans.get_byterange(&name.location()))
                        .map_or(range.start, |r| r.start);
                    Pattern {
                        binding: binding.map(Located::into_value),
                        binding_start,
                        range,
                        pattern,
                    }
                })
                .collect();
            let action = line.reduce_action.as_ref().and_then(token_stream_range);
            let braces = line
                .reduce_action
                .as_ref()
                .and_then(first_group)
                .filter(|group| group.delimiter() == Delimiter::Brace)
                .map(|group| group.span().byte_range());
            // Whitespace before the next alternative or closing semicolon
            // still belongs to the production. The action itself does not.
            let start = spans
                .get_byterange(&line.separator_location)
                .map_or(0, |r| r.start);
            let end = if let Some(action) = &action {
                action.start
            } else if let Some(next) = lines.peek() {
                spans
                    .get_byterange(&next.separator_location)
                    .map_or(content.len(), |r| r.start)
            } else {
                let end = tokens.last().map_or(declaration.range.end, |t| t.range.end);
                content[end..].find(';').map_or(content.len(), |i| end + i)
            };
            rule_lines.push(Production {
                range: start..end,
                action,
                braces,
                tokens,
            });
        }
        Rule {
            declaration,
            rule_lines,
        }
    }
}

fn first_group(stream: &TokenStream) -> Option<proc_macro2::Group> {
    match stream.clone().into_iter().next()? {
        TokenTree::Group(group) => Some(group),
        _ => None,
    }
}

fn token_stream_range(stream: &TokenStream) -> Option<Range<usize>> {
    let mut ranges = stream.clone().into_iter().filter_map(token_tree_range);
    let first = ranges.next()?;
    let range = ranges.fold(first, |acc, range| {
        acc.start.min(range.start)..acc.end.max(range.end)
    });
    Some(range)
}

fn token_tree_range(token: TokenTree) -> Option<Range<usize>> {
    match token {
        TokenTree::Group(group) => {
            let stream_range = token_stream_range(&group.stream());
            let open = group.span_open().byte_range();
            let close = group.span_close().byte_range();
            let delimiter_range = open.start.min(close.start)..open.end.max(close.end);
            Some(if let Some(stream_range) = stream_range {
                delimiter_range.start.min(stream_range.start)
                    ..delimiter_range.end.max(stream_range.end)
            } else {
                delimiter_range
            })
        }
        TokenTree::Ident(ident) => Some(ident.span().byte_range()),
        TokenTree::Punct(punct) => Some(punct.span().byte_range()),
        TokenTree::Literal(lit) => Some(lit.span().byte_range()),
    }
}
