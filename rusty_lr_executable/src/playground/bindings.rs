//! Syntax-only source links for the browser inspector.
//! Keep the original alternatives until the selected table and its rule IDs are final.
use super::{GrammarArgs, Location, Optimization, Project, arguments, json};
use proc_macro2::{Delimiter, TokenStream, TokenTree};
use rusty_lr_parser::grammar::{ListOperand, SyntaxRule};
use rusty_lr_parser::terminal_info::TerminalName;
use rusty_lr_parser::{PatternArgs, RuleLineArgs};
use serde::Serialize;
use std::collections::HashMap;

type Span = [usize; 2]; // UTF-8 byte boundaries in the grammar editor.

#[derive(Serialize)]
struct Slot {
    child: usize,
    position: usize,
    name: Option<String>,
    declaration: Option<Span>,
    pattern: Span,
    items: Vec<Span>,
    refs: Vec<Span>,
}

#[derive(Serialize)]
struct Written {
    lhs: Span,
    slots: Vec<Slot>,
    refs: Vec<Span>,
    partial: bool,
    rewritten: bool,
}

#[derive(Serialize, Default)]
struct Origin {
    generated: bool,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    inline: Vec<Vec<(String, Origin)>>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    alternatives: Vec<Choice>,
    // An annotation for the display only. It never controls traversal.
    untyped_list: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    written: Option<Written>,
    // An empty occurrence uses a boundary index, never a synthetic node ID.
    #[serde(skip_serializing_if = "Option::is_none")]
    list: Option<Vec<(usize, &'static str)>>,
}

#[derive(Serialize)]
struct Choice {
    // Each child must be a terminal at one of the stated input positions.
    guards: Vec<(usize, Vec<usize>)>,
    origin: Origin,
}

fn canonical(name: &str) -> &str {
    name.strip_prefix("r#").unwrap_or(name)
}

// Accept a small expression language as a whole. A token walk through
// arbitrary Rust could confuse fields, shadowed locals and macro arguments
// with reads. Even on failure, declarations and input matches remain valid.
fn direct(stream: TokenStream, slots: &[Slot], out: &mut Vec<(usize, Span)>) -> Option<()> {
    let mut tokens = stream.into_iter().peekable();
    while let Some(first) = tokens.next() {
        let start = first.span().byte_range().start;
        let mut token = first;
        let mut prefix = None;
        if let TokenTree::Punct(p) = &token {
            if !matches!(p.as_char(), '@' | '$') {
                return None;
            }
            prefix = Some(p.as_char());
            token = tokens.next()?;
        }
        let end = token.span().byte_range().end;
        let position = match token {
            TokenTree::Group(g)
                if prefix.is_none()
                    && matches!(g.delimiter(), Delimiter::Parenthesis | Delimiter::Bracket) =>
            {
                direct(g.stream(), slots, out)?;
                None
            }
            TokenTree::Ident(id) if prefix != Some('$') => {
                let text = id.to_string();
                Some(
                    1 + slots.iter().rposition(|s| {
                        s.name.as_deref().map(canonical) == Some(canonical(&text))
                    })?,
                )
            }
            TokenTree::Punct(p) if prefix == Some('@') && p.as_char() == '$' => Some(0),
            TokenTree::Literal(lit) if prefix.is_some() => {
                let pos = lit.to_string().parse::<usize>().ok()?;
                if pos > slots.len() || (pos == 0 && prefix != Some('@')) {
                    return None;
                }
                Some(pos)
            }
            TokenTree::Literal(_) => None,
            _ => return None,
        };
        if let Some(pos) = position {
            out.push((pos, [start, end]));
        }
        if let Some(next) = tokens.next()
            && !matches!(next, TokenTree::Punct(p) if p.as_char() == ',')
        {
            return None;
        }
    }
    Some(())
}

fn references(action: &TokenStream, slots: &[Slot]) -> Option<Vec<(usize, Span)>> {
    let mut tokens = action.clone().into_iter();
    let TokenTree::Group(group) = tokens.next()? else {
        return None;
    };
    if group.delimiter() != Delimiter::Brace || tokens.next().is_some() {
        return None;
    }
    let mut found = Vec::new();
    direct(group.stream(), slots, &mut found)?;
    Some(found)
}

fn written(
    args: &GrammarArgs,
    lhs: Location,
    line: &RuleLineArgs,
    rule: &SyntaxRule,
) -> Option<Written> {
    let span = |loc| {
        let r = args.span_manager.get_byterange(&loc)?;
        (r.start < r.end).then_some([r.start, r.end])
    };
    let tokens = &rule.tokens;
    // A normalized optional can disappear or acquire a take marker. Keep
    // independently identifiable siblings, retaining their original numbering.
    let mut slots = Vec::new();
    let mut rewritten = tokens.len() != line.tokens.len();
    for (position, (binding, pattern)) in line.tokens.iter().enumerate() {
        let mut matches = tokens
            .iter()
            .enumerate()
            .filter(|(_, t)| t.location == pattern.location());
        let (Some((child, token)), None) = (matches.next(), matches.next()) else {
            rewritten = true;
            continue;
        };
        rewritten |= child != position;
        let actual = token
            .mapto
            .as_ref()
            .filter(|n| n.location() != Location::CallSite && n.value() != "_");
        let mut items = Vec::new();
        let mut part = pattern;
        loop {
            match part {
                // Lowering moves discards to the base and removes singleton
                // groups. Neither wrapper consumes an item index.
                PatternArgs::Exclamation { base, .. } => part = base,
                PatternArgs::Group { alternatives, .. }
                    if alternatives.len() == 1 && alternatives[0].len() == 1 =>
                {
                    part = &alternatives[0][0];
                }
                PatternArgs::Sep { base, .. }
                | PatternArgs::Star { base, .. }
                | PatternArgs::Plus { base, .. }
                | PatternArgs::Counted { base, .. } => {
                    items.push(span(base.location())?);
                    part = base;
                }
                _ => break,
            }
        }
        slots.push(Slot {
            child,
            position: position + 1,
            name: actual.map(|n| n.value().clone()),
            declaration: binding.as_ref().and_then(|n| span(n.location())),
            pattern: span(pattern.location())?,
            items,
            refs: vec![],
        });
    }
    let mut written = Written {
        lhs: span(lhs)?,
        slots,
        refs: vec![],
        partial: false,
        rewritten,
    };
    if !rewritten && let Some(action) = &line.reduce_action {
        if let Some(refs) = references(action, &written.slots) {
            for (position, range) in refs {
                if position == 0 {
                    written.refs.push(range);
                } else {
                    written.slots[position - 1].refs.push(range);
                }
            }
        } else {
            written.partial = true;
        }
    }
    Some(written)
}

// Compare the pre-merge terminal identity, including the fallback. A
// merged class's pretty name cannot distinguish its source alternatives.
fn terminal_ids(project: &Project, input: &str) -> Vec<usize> {
    let g = &project.grammar;
    let literal = |code: u32| {
        g.terminals.iter().position(|t| matches!(t.name,TerminalName::CharRange(a,b) if (a as u32..=b as u32).contains(&code))).unwrap_or(g.other_terminal_index)
    };
    if g.is_char {
        input.chars().map(|c| literal(c as u32)).collect()
    } else if g.is_u8 {
        input.bytes().map(|b| literal(b as u32)).collect()
    } else {
        input
            .split_whitespace()
            .map(|name| {
                g.terminals_index
                    .get(&TerminalName::Ident(name.into()))
                    .copied()
                    .unwrap_or(g.other_terminal_index)
            })
            .collect()
    }
}

// Reuse the same validation for surviving productions, inlined aliases
// and pre-merge alternatives. Every layer carries its own source slots.
struct Sources<'a> {
    project: &'a Project,
    args: &'a GrammarArgs,
    lines: HashMap<(usize, usize), (&'a rusty_lr_parser::RuleDefArgs, &'a RuleLineArgs)>,
    terminals: Vec<usize>,
}

impl Sources<'_> {
    fn describe(
        &self,
        name: &str,
        generated: bool,
        rule: &SyntaxRule,
        list: Option<Vec<ListOperand>>,
        untyped: bool,
    ) -> Origin {
        let mut origin = Origin {
            generated,
            ..Origin::default()
        };
        let Some(alternatives) = rule.merged_sources(&self.project.grammar) else {
            return Origin::default();
        };
        if !alternatives.is_empty() {
            for alt in alternatives.iter() {
                if alt.rule.tokens.len() != rule.tokens.len() {
                    return Origin::default();
                }
                let guards = alt
                    .guards
                    .iter()
                    .map(|(child, ids)| {
                        let matches = self
                            .terminals
                            .iter()
                            .enumerate()
                            .filter_map(|(i, t)| ids.contains(t).then_some(i))
                            .collect();
                        (*child, matches)
                    })
                    .collect();
                origin.alternatives.push(Choice {
                    guards,
                    origin: self.describe(name, generated, &alt.rule, list.clone(), untyped),
                });
            }
            return origin;
        }
        origin.inline = rule
            .inline_sources(&self.project.grammar)
            .into_iter()
            .map(|chain| {
                chain
                    .iter()
                    .map(|unit| {
                        let list = unit.rule.unit_list().map(|item| vec![item]);
                        (
                            unit.name.clone(),
                            self.describe(&unit.name, unit.generated, &unit.rule, list, true),
                        )
                    })
                    .collect()
            })
            .collect();
        if generated {
            origin.untyped_list = list.is_some() && untyped;
            origin.list = list.map(|parts| {
                parts
                    .into_iter()
                    .map(|p| match p {
                        ListOperand::Item(i) => (i, "item"),
                        ListOperand::List(i) => (i, "list"),
                        ListOperand::Empty(i) => (i, "empty"),
                    })
                    .collect()
            });
        } else if let Location::Range(a, b) = rule.separator_location
            && let Some((def, line)) = self.lines.get(&(a, b))
            && def.name.value() == name
        {
            origin.written = written(self.args, def.name.location(), line, rule);
        }
        origin
    }
}

fn origins(project: &Project, args: &GrammarArgs, input: &str) -> Vec<Origin> {
    let grammar = &project.grammar;
    let mut source = Sources {
        project,
        args,
        lines: HashMap::new(),
        terminals: if grammar.optimize {
            terminal_ids(project, input)
        } else {
            vec![]
        },
    };
    for def in &args.rules {
        for line in &def.rule_lines {
            if let Location::Range(a, b) = line.separator_location {
                source.lines.insert((a, b), (def, line));
            }
        }
    }
    grammar
        .builder
        .rules
        .iter()
        .enumerate()
        .map(|(id, production)| {
            let Some((nt, local)) = grammar.get_rule_by_id(id) else {
                return Origin::default();
            };
            let rule = &nt.rules[local];
            if !std::ptr::eq(nt, &grammar.nonterminals[production.rule.lhs])
                || !rule
                    .tokens
                    .iter()
                    .map(|t| t.symbol)
                    .eq(production.rule.rhs.iter().copied())
            {
                return Origin::default();
            }
            source.describe(
                nt.name.value(),
                nt.is_auto_generated(),
                rule,
                grammar.list_operands(production.rule.lhs, local),
                nt.ruletype.is_none(),
            )
        })
        .collect()
}

// Follow the selected actions, never search for a corresponding branch
// in another parse. The arena is append-only. Restores reuse the observer
// state attached to the saved stack index. A fold has two edges (the last
// terminal, then the goto after popping the whole folded production).
fn bypasses(
    project: &Project,
    trace: &super::timeline::Trace,
    input: &str,
) -> Result<std::collections::BTreeMap<usize, Vec<usize>>, String> {
    use super::timeline::{self, Event};
    use rusty_lr_core::{Symbol, TerminalSymbol};
    let g = &project.grammar;
    let mut paths = std::collections::BTreeMap::new();
    if !g.optimize {
        return Ok(paths);
    }
    let (entry, _) = timeline::entry(g, Some(&trace.start))?;
    let tokens = timeline::classify(g, input)?;
    let (initial, _) = g
        .syntax_edge(0, Symbol::Terminal(TerminalSymbol::VirtualStart(entry)))
        .ok_or("Missing syntax start edge.")?;
    let mut states = vec![initial; trace.nodes.len()];
    for (i, node) in trace.nodes.iter().enumerate() {
        let before = &trace.steps[node.step - 1].stack;
        let (keep, symbol) = if let Some(children) = &node.children {
            let (rule, extra) = match trace.steps[node.step].event {
                Event::Reduce { rule } => (rule, 0),
                Event::Shift { fold: Some(id), .. } => (id, 1),
                _ => return Err("Missing syntax production.".into()),
            };
            (
                (before.len() + extra)
                    .checked_sub(children.len())
                    .ok_or("Invalid syntax stack.")?,
                Symbol::NonTerminal(g.builder.rules[rule].rule.lhs),
            )
        } else {
            (
                before.len(),
                Symbol::Terminal(TerminalSymbol::Terminal(tokens[node.from].0)),
            )
        };
        let state = before[..keep].last().map_or(initial, |&n| states[n]);
        let (next, path) = g
            .syntax_edge(state, symbol)
            .ok_or("Missing syntax edge after optimization.")?;
        states[i] = next;
        if !path.is_empty() {
            paths.insert(i, path.to_vec());
        }
    }
    Ok(paths)
}

pub(super) fn inspect(
    source: &str,
    input: &str,
    start: Option<&str>,
    level: &str,
    recovery: bool,
) -> Result<Vec<u8>, String> {
    #[derive(Serialize)]
    struct View {
        #[serde(flatten)]
        trace: super::timeline::Trace,
        #[serde(skip_serializing_if = "std::collections::BTreeMap::is_empty")]
        bypasses: std::collections::BTreeMap<usize, Vec<usize>>,
        #[serde(skip_serializing_if = "std::collections::BTreeMap::is_empty")]
        single_items: std::collections::BTreeMap<usize, (usize, usize)>,
        #[serde(skip_serializing_if = "std::collections::BTreeMap::is_empty")]
        cells: std::collections::BTreeMap<usize, (usize, String)>,
        classes: Vec<usize>,
        origins: Vec<Origin>,
        #[serde(skip_serializing_if = "std::ops::Not::not")]
        recovery_unavailable: bool,
        explicit_location: bool,
        #[serde(skip_serializing_if = "Option::is_none")]
        level: Option<&'static str>,
    }
    let mut args = arguments(source)?;
    let selected = if level == "grammar" {
        args.optimization
    } else {
        level.parse::<Optimization>()?
    };
    args.optimization = selected;
    let mut project = Project::resolve(args.clone())?;
    project.grammar.track_binding_origins();
    let project = project.finish_table(None)?;
    // Recovery needs complete pre-token stacks. Compressed shifts and
    // bypassed reductions currently only support ordinary inspection.
    let recovery_unavailable =
        recovery && project.grammar.error_used && selected != Optimization::None;
    let trace =
        project.walk_with_recovery(input, start, None, recovery && !recovery_unavailable)?;
    // The compact branch view can show one LR item without guessing which
    // production the stack belongs to. Leave multi-item states to Context.
    let mut single_items = std::collections::BTreeMap::new();
    let mut cells = std::collections::BTreeMap::new();
    let classes = super::timeline::classify(&project.grammar, input)?
        .into_iter()
        .map(|(id, _)| id)
        .collect::<Vec<_>>();
    if trace.branches.len() > 1 {
        use super::timeline::Event;
        use rusty_lr_core::TerminalSymbol;
        for (i, step) in trace.steps.iter().enumerate() {
            if let Event::Fork { on_error: None, .. } = &step.event
                && let Some(analysis) = project.grammar.analysis_index(step.state)
            {
                let term = classes
                    .get(step.pos)
                    .copied()
                    .map_or(TerminalSymbol::Eof, TerminalSymbol::Terminal);
                cells.insert(i, (analysis, term.to_string()));
            }
            let state = &project.grammar.states[step.state];
            if let [item] = state.ruleset.as_slice() {
                single_items.insert(step.state, (item.production_idx, item.dot));
            }
        }
    }
    json(&View {
        recovery_unavailable,
        bypasses: bypasses(&project, &trace, input)?,
        single_items,
        cells,
        classes,
        trace,
        level: match selected {
            Optimization::None => None,
            Optimization::Balanced => Some("balanced"),
            Optimization::Speed => Some("speed"),
            Optimization::Size => Some("size"),
        },
        origins: origins(&project, &args, input),
        explicit_location: !args.location_typename.is_empty(),
    })
}
