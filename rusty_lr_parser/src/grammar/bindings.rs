//! Syntax-only repetition metadata for the Playground.
//! Lowering knows the role of every occurrence, even when no action is
//! emitted and the same symbol occurs as both item and separator.
use super::{Grammar, TerminalClassDefinition};
pub use crate::nonterminal_info::Rule as SyntaxRule;
use crate::nonterminal_info::Rule;
use rusty_lr_core::{Symbol, TerminalSymbol};
use std::collections::BTreeMap;
use std::rc::Rc;

type Operand = Symbol<TerminalSymbol<usize>, usize>;

#[derive(Clone, Copy)]
pub(crate) enum Part {
    Item,
    List,
    Separator,
}

/// Occurrences in the syntax tree of a single generated list production.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ListOperand {
    /// A complete item, even when the item is itself a list.
    Item(usize),
    /// Another block of this same list.
    List(usize),
    /// An absent optional item immediately before this child or at the end.
    Empty(usize),
}

// Per-production metadata. The optimizer may discard whole productions
// or compact the nonterminal array. Neither changes a surviving occurrence.
#[derive(Default, Clone)]
pub(crate) struct Syntax {
    list: Option<Vec<(Option<Operand>, Part)>>,
    // The syntax chain belongs to one use of a substituted symbol.
    // The same terminal can carry unrelated aliases in different slots.
    inline: Vec<(Operand, Vec<Inline>)>,
    merged: Vec<Alternative>,
    // A terminal merge can precede mandatory optional expansion. Remember
    // which pre-expansion slot each remaining logical occurrence came from.
    projected: Option<Vec<(Operand, usize, bool)>>,
}

/// A source alternative retained through terminal partitioning. Guards use
/// the original terminal IDs, which survive class merging and range coalescing.
#[doc(hidden)]
#[derive(Clone)]
pub struct Alternative {
    pub rule: Rule,
    pub guards: Vec<(usize, Vec<usize>)>,
}

#[doc(hidden)]
#[derive(Clone)]
pub struct Inline {
    pub name: String,
    pub generated: bool,
    pub rule: Rc<Rule>,
}

impl Syntax {
    // The optional can itself have an inlined child. Copy those wrappers
    // into each taken variant without attaching them to an absent site.
    pub(super) fn prepare_optional(&mut self, g: &Grammar, rule: &Rule, optional: usize) {
        if !self.merged.is_empty() && self.projected.is_none() {
            self.projected = Some(
                rule.tokens
                    .iter()
                    .enumerate()
                    .map(|(i, t)| (t.symbol, i, false))
                    .collect(),
            );
        }
        let Some(child) = g.nonterminals[optional]
            .rules
            .iter()
            .find(|r| r.tokens.len() == 1)
        else {
            return;
        };
        let Some((_, aliases)) = child.syntax.inline.first() else {
            return;
        };
        if self.inline.is_empty() {
            self.inline=rule.tokens.iter().filter(|t| !matches!(t.symbol,Symbol::NonTerminal(n) if Grammar::take_order(&g.nonterminals[n]).is_some())).map(|t|(t.symbol,vec![])).collect();
        }
        for (s, units) in &mut self.inline {
            if *s == Symbol::NonTerminal(optional) {
                units.extend_from_slice(aliases);
            }
        }
    }

    pub(super) fn expand(&mut self, optional: Operand, present: Option<Operand>) {
        if let Some(positions) = &mut self.projected
            && let Some(i) = positions.iter().position(|p| p.0 == optional)
        {
            if let Some(next) = present {
                positions[i] = (next, positions[i].1, true);
            } else {
                positions.remove(i);
            }
        }
        if let Some(i) = self.inline.iter().position(|entry| entry.0 == optional) {
            if let Some(s) = present {
                self.inline[i].0 = s;
            } else {
                self.inline.remove(i);
            }
        }
        if let Some(parts) = &mut self.list {
            if let Some(p) = parts.iter_mut().find(|p| p.0 == Some(optional)) {
                p.0 = present;
            } else {
                self.list = None;
            }
        }
    }

    pub(super) fn reverse(&mut self) {
        if let Some(parts) = &mut self.list {
            parts.reverse();
        }
        self.inline.reverse();
    }

    pub(super) fn remap(&mut self, map: impl Fn(Operand) -> Operand) {
        for (symbol, _) in &mut self.inline {
            *symbol = map(*symbol);
        }
        if let Some(parts) = &mut self.list {
            for (symbol, _) in parts {
                *symbol = symbol.map(&map);
            }
        }
    }
}

impl Rule {
    fn attach(&mut self, i: usize, layers: &[Inline]) {
        if self.syntax.inline.is_empty() {
            self.syntax.inline = self.tokens.iter().map(|t| (t.symbol, vec![])).collect();
        }
        self.syntax.inline[i].1.extend_from_slice(layers);
        for alt in &mut self.syntax.merged {
            alt.rule.attach(i, layers);
        }
    }

    /// Unit productions in the original outside-to-inside order.
    #[doc(hidden)]
    pub fn inline_sources(&self, g: &Grammar) -> Vec<&[Inline]> {
        if self.syntax.inline.is_empty() {
            return vec![];
        }
        let mut layers = self.syntax.inline.iter();
        self.tokens
            .iter()
            .map(|token| {
                if self.tokens.len() != self.syntax.inline.len()
                    && let Symbol::NonTerminal(n) = token.symbol
                    && g.nonterminals
                        .get(n)
                        .is_some_and(|nt| Grammar::take_order(nt).is_some())
                {
                    &[][..]
                } else {
                    layers.next().map_or(&[][..], |entry| entry.1.as_slice())
                }
            })
            .collect()
    }

    #[doc(hidden)]
    pub fn unit_list(&self) -> Option<ListOperand> {
        match self.syntax.list.as_deref()? {
            [(_, Part::Item)] => Some(ListOperand::Item(0)),
            [(_, Part::List)] => Some(ListOperand::List(0)),
            _ => None,
        }
    }

    #[doc(hidden)]
    pub fn merged_sources(&self, g: &Grammar) -> Option<std::borrow::Cow<'_, [Alternative]>> {
        let Some(logical) = &self.syntax.projected else {
            return Some(std::borrow::Cow::Borrowed(&self.syntax.merged));
        };
        // Rebuild the source view only. The real builder rule remains
        // untouched. A take marker shares the location of its optional.
        let mut physical = Vec::new();
        let mut slots = logical.iter();
        for token in &self.tokens {
            let marker = matches!(token.symbol,Symbol::NonTerminal(n) if Grammar::take_order(&g.nonterminals[n]).is_some());
            let &(symbol, index, expanded) = slots.as_slice().first()?;
            if !marker {
                if token.symbol != symbol {
                    return None;
                }
                slots.next();
            } else if !expanded {
                return None;
            }
            physical.push((index, expanded));
        }
        if slots.len() != 0 {
            return None;
        }
        let current = self.inline_sources(g);
        let mut choices = self.syntax.merged.clone();
        for alt in &mut choices {
            for (pos, _) in &mut alt.guards {
                *pos = physical.iter().position(|&(index, _)| index == *pos)?;
            }
            let mut tokens = vec![];
            let mut inline = vec![];
            for (i, &(index, expanded)) in physical.iter().enumerate() {
                let original = alt.rule.tokens.get(index)?;
                let mut token = self.tokens[i].clone();
                token.location = original.location;
                if !expanded {
                    token.mapto = original.mapto.clone();
                }
                let aliases = if expanded {
                    current.get(i).copied().unwrap_or_default().to_vec()
                } else {
                    alt.rule
                        .syntax
                        .inline
                        .get(index)
                        .map(|(_, v)| v.clone())
                        .unwrap_or_default()
                };
                inline.push((token.symbol, aliases));
                tokens.push(token);
            }
            alt.rule.tokens = tokens;
            alt.rule.syntax.inline = inline;
        }
        Some(std::borrow::Cow::Owned(choices))
    }
}

impl Grammar {
    /// Retain source evidence during optimization. Call before `optimize`.
    /// The WASM module also serves replay and analysis requests, which
    /// have no need to retain alternative snapshots or transition history.
    #[doc(hidden)]
    pub fn track_binding_origins(&mut self) {
        self.track_bindings = true;
    }

    /// State before unreachable rows were removed. Optimized tables can
    /// merge distinct conflict cells, so they have no such correspondence.
    #[doc(hidden)]
    pub fn analysis_index(&self, state: usize) -> Option<usize> {
        self.analysis_indices.get(state).copied()
    }

    /// Advance the pre-compaction observer with an already chosen symbol.
    /// Its result contains only the forced unit productions on this edge.
    #[doc(hidden)]
    pub fn syntax_edge(&self, state: usize, symbol: Operand) -> Option<(usize, &[usize])> {
        let (target, ids) = self.syntax_edges.get(state)?.get(&symbol)?;
        Some((*target, ids))
    }

    // Walk exactly the resolved unit chains. A chain with a cycle is
    // never in the replacement map. No action or generated name is read.
    pub(super) fn inline_lists(&mut self, replace: &BTreeMap<usize, (Operand, Vec<usize>)>) {
        if !self.track_bindings {
            return;
        }
        let units: BTreeMap<_, _> = replace
            .keys()
            .map(|&id| {
                let nt = &self.nonterminals[id];
                (
                    id,
                    Inline {
                        name: if nt.is_auto_generated() {
                            nt.pretty_name.clone()
                        } else {
                            nt.name.value().clone()
                        },
                        generated: nt.is_auto_generated(),
                        rule: Rc::new(nt.rules[0].clone()),
                    },
                )
            })
            .collect();
        for (id, nt) in self.nonterminals.iter_mut().enumerate() {
            if replace.contains_key(&id) {
                continue;
            }
            for rule in &mut nt.rules {
                for i in 0..rule.tokens.len() {
                    let mut symbol = rule.tokens[i].symbol;
                    let mut path = vec![];
                    while let Symbol::NonTerminal(n) = symbol
                        && let Some(unit) = units.get(&n)
                    {
                        path.push(unit.clone());
                        symbol = unit.rule.tokens[0].symbol;
                    }
                    if !path.is_empty() {
                        rule.attach(i, &path);
                    }
                }
                rule.syntax.remap(|s| match s {
                    Symbol::NonTerminal(n) if replace.contains_key(&n) => replace[&n].0,
                    _ => s,
                });
            }
        }
    }

    pub(super) fn merge_sources(&mut self, map: &[usize], first: &[bool]) {
        if !self.track_bindings {
            return;
        }
        let project = |s| match s {
            Symbol::Terminal(TerminalSymbol::Terminal(c)) => {
                Symbol::Terminal(TerminalSymbol::Terminal(map[c]))
            }
            _ => s,
        };
        let classes = &self.terminal_classes;
        for nt in &mut self.nonterminals {
            // A generated group such as (A | B) can hold different
            // inlined source rules even when both terminals now merge.
            let need_sources = !nt.is_auto_generated()
                || nt
                    .rules
                    .iter()
                    .any(|r| !r.syntax.inline.is_empty() || !r.syntax.merged.is_empty());
            let mut groups = BTreeMap::<Vec<Operand>, Vec<usize>>::new();
            for (i, rule) in nt.rules.iter_mut().enumerate() {
                rule.syntax.remap(project);
                if need_sources {
                    groups
                        .entry(rule.tokens.iter().map(|t| project(t.symbol)).collect())
                        .or_default()
                        .push(i);
                }
            }
            for indices in groups.values().filter(|g| g.len() > 1) {
                let removed = |i: usize| {
                    nt.rules[i].tokens.iter().any(|t| matches!(t.symbol, Symbol::Terminal(TerminalSymbol::Terminal(c)) if !first[c]))
                };
                if !indices.iter().any(|&i| removed(i)) {
                    continue;
                }
                let kept: Vec<_> = indices.iter().copied().filter(|&i| !removed(i)).collect();
                let mut choices = vec![];
                for &i in indices {
                    let r = &nt.rules[i];
                    if r.syntax.merged.is_empty() {
                        choices.push(Alternative {
                            rule: r.clone(),
                            guards: vec![],
                        });
                    } else {
                        choices.extend(r.syntax.merged.iter().cloned());
                    }
                    let len = r.syntax.merged.len().max(1);
                    for choice in choices.iter_mut().rev().take(len) {
                        add_guards(choice, r, classes);
                    }
                }
                for i in kept {
                    nt.rules[i].syntax.merged = choices.clone();
                }
            }
        }
    }
}

fn add_guards(choice: &mut Alternative, rule: &Rule, classes: &[TerminalClassDefinition]) {
    for (i, t) in rule.tokens.iter().enumerate() {
        if let Symbol::Terminal(TerminalSymbol::Terminal(c)) = t.symbol
            && !choice.guards.iter().any(|(pos, _)| *pos == i)
        {
            choice.guards.push((i, classes[c].terminals.clone()));
        }
    }
}

impl Grammar {
    pub(crate) fn record_list(&mut self, lhs: usize, alternatives: &[&[Part]]) {
        let rules = &mut self.nonterminals[lhs].rules;
        debug_assert_eq!(rules.len(), alternatives.len());
        for (rule, parts) in rules.iter_mut().zip(alternatives) {
            debug_assert_eq!(rule.tokens.len(), parts.len());
            if rule.tokens.len() != parts.len() {
                continue;
            }
            let operands = rule
                .tokens
                .iter()
                .zip(*parts)
                .map(|(t, &role)| (Some(t.symbol), role));
            rule.syntax.list = Some(operands.collect());
        }
    }

    pub(crate) fn record_counted(&mut self, lhs: usize, item: Operand) {
        // The base was resolved before any blocks were allocated. Only a
        // newly allocated block can occur in a non-item position here.
        for rule in &mut self.nonterminals[lhs].rules {
            let operands = rule.tokens.iter().map(|t| {
                let role = if t.symbol == item {
                    Part::Item
                } else {
                    Part::List
                };
                (Some(t.symbol), role)
            });
            rule.syntax.list = Some(operands.collect());
        }
    }

    /// Ordered child indices for a generated list production. Separators
    /// never produce items. An empty sequence proves an empty list. Missing
    /// evidence and unexpected rewrites return None.
    #[doc(hidden)]
    pub fn list_operands(&self, lhs: usize, local: usize) -> Option<Vec<ListOperand>> {
        let rule = self.nonterminals.get(lhs)?.rules.get(local)?;
        if self.optimize && !self.track_bindings {
            return None;
        }
        let parts = rule.syntax.list.as_ref()?;
        let mut result = Vec::new();
        let mut child = 0;
        for &(symbol, role) in parts {
            let Some(symbol) = symbol else {
                match role {
                    Part::Item => result.push(ListOperand::Empty(child)),
                    Part::Separator => (),
                    Part::List => return None,
                }
                continue;
            };
            // A trial marker can be kept or removed after expansion. Only
            // skip actual take productions, never arbitrary empty nodes.
            while let Some(Symbol::NonTerminal(n)) = rule.tokens.get(child).map(|t| t.symbol)
                && Self::take_order(&self.nonterminals[n]).is_some()
            {
                child += 1;
            }
            if rule.tokens.get(child)?.symbol != symbol {
                return None;
            }
            match role {
                Part::Item => result.push(ListOperand::Item(child)),
                Part::List => result.push(ListOperand::List(child)),
                Part::Separator => (),
            }
            child += 1;
        }
        (child == rule.tokens.len()).then_some(result)
    }
}

#[cfg(test)]
mod tests {
    use super::ListOperand::{Item, List};
    use crate::grammar::tests::build_full;
    use quote::quote;

    fn recursive_rule(grammar: &super::Grammar) -> (usize, usize) {
        grammar
            .nonterminals
            .iter()
            .enumerate()
            .find_map(|(lhs, nt)| {
                nt.rules
                    .iter()
                    .position(|r| r.syntax.list.as_ref().is_some_and(|v| v.len() == 3))
                    .map(|local| (lhs, local))
            })
            .unwrap()
    }

    #[test]
    fn syntax_roles_survive_action_removal_but_reject_changed_operands() {
        let mut grammar = build_full(quote! {
            %optimize none;
            %tokentype char;
            %start S;
            S: xs=$sep(A, ',');
            A(_): 'a';
        });
        let (lhs, local) = recursive_rule(&grammar);
        let expected = Some(vec![List(0), Item(2)]);
        assert_eq!(grammar.list_operands(lhs, local), expected);
        assert!(
            grammar.nonterminals[lhs].rules[local]
                .reduce_action
                .take()
                .is_some()
        );
        assert_eq!(grammar.list_operands(lhs, local), expected);
        grammar.nonterminals[lhs].rules[local].tokens.swap(1, 2);
        assert_eq!(grammar.list_operands(lhs, local), None);
    }

    #[test]
    fn no_action_and_identical_symbols_still_have_distinct_roles() {
        let grammar = build_full(quote! {
            %optimize none;
            %tokentype char;
            %start S;
            S: xs=$sep(A, A);
            A: 'a';
        });
        let (lhs, local) = recursive_rule(&grammar);
        assert!(
            grammar.nonterminals[lhs].rules[local]
                .reduce_action
                .is_none()
        );
        assert_eq!(
            grammar.list_operands(lhs, local),
            Some(vec![Item(0), List(2)])
        );
        let mut optimized = crate::grammar::tests::build_grammar_only(quote! {
            %tokentype char;
            %start S;
            S: xs=$sep(A, A);
            A: 'a';
        });
        optimized.track_binding_origins();
        optimized.optimize(25);
        optimized.builder = optimized.create_builder().unwrap();
        optimized.build_grammar();
        assert!(!optimized.syntax_edges.is_empty());
        let (lhs, local) = recursive_rule(&optimized);
        let roles = optimized.list_operands(lhs, local).unwrap();
        assert!(roles == [List(0), Item(2)] || roles == [Item(0), List(2)]);
    }
}
