//! Terminal equivalence-class merging, `char`/`u8` range coalescing,
//! and terminal-merge/unused-terminal diagnostic emission.

use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use std::collections::BTreeMap;
use std::collections::BTreeSet;

use super::super::TerminalClassDefinition;
use super::Grammar;
use crate::error::Info;
use crate::error::Warning;
use crate::nonterminal_info::{ReduceAction, Rule};
use crate::parser::location::Located;
use crate::terminal_info::TerminalName;

#[derive(PartialEq, Eq, PartialOrd, Ord)]
enum PureActionKey {
    Identity(usize),
    VecInit(usize),
    VecPush { vec_idx: usize, elem_idx: usize },
    VecConcat,
    VecCollect,
    VecEmpty,
    OptionSome(usize),
    OptionNone,
    Tuple(Vec<usize>),
}

/// Two completed productions in one LR state must match suffixes of the
/// same stack. Compare under the proposed partition, before deleting rules.
fn may_compete(a: &Rule, b: &Rule, class: &[usize]) -> bool {
    let normalize = |symbol| match symbol {
        Symbol::Terminal(TerminalSymbol::Terminal(t)) => {
            Symbol::Terminal(TerminalSymbol::Terminal(class[t]))
        }
        _ => symbol,
    };
    a.tokens
        .iter()
        .rev()
        .zip(b.tokens.iter().rev())
        .all(|(a, b)| normalize(a.symbol) == normalize(b.symbol))
}

/// Within one rule context, process each proposed class in production
/// order. Every gap containing a competing reduction starts a new group.
fn split_competing_alternatives(
    rules: &[Rule],
    group: BTreeMap<usize, usize>,
    class: &[usize],
    term_sets: &mut BTreeSet<BTreeSet<usize>>,
) {
    let mut ordered: Vec<_> = group.into_iter().map(|(t, i)| (class[t], i, t)).collect();
    ordered.sort_unstable();
    for members in ordered.chunk_by(|a, b| a.0 == b.0) {
        let mut start = 0;
        for (n, pair) in members.windows(2).enumerate() {
            let (_, prev, _) = pair[0];
            let (_, next, _) = pair[1];
            if rules[prev + 1..next]
                .iter()
                .any(|r| may_compete(&rules[next], r, class))
            {
                // The last segment is already separated by the sets for earlier segments.
                term_sets.insert(
                    members[start..=n]
                        .iter()
                        .map(|&(_, _, term)| term)
                        .collect(),
                );
                start = n + 1;
            }
        }
    }
}

impl Grammar {
    /// Merge terminals that share precedence and appear in identical rule contexts into
    /// a single `TerminalClass`, removing redundant duplicate productions.
    ///
    /// Returns `None` if a duplicate production (reduce/reduce conflict) is encountered so
    /// the outer optimization loop can abort immediately.
    pub(super) fn merge_equivalent_terminal_classes(&mut self) -> Option<bool> {
        // We are trying to find the 'minimum partitioning' of terminals
        // First we collect all the *groups* of terminals
        // Then we calculate the *minimal partitioning* to compress the groups
        let mut term_sets = BTreeSet::new();
        term_sets.insert((0..self.terminal_classes.len()).collect());

        // collect precedence orders
        // all terminals in one class must have same precedence order
        let mut precedence_sets: BTreeMap<_, BTreeSet<usize>> = Default::default();
        for (term_idx, term) in self.terminals.iter().enumerate() {
            let class = self.terminal_class_id[term_idx];
            let level = term.precedence.map(Located::into_value);
            precedence_sets.entry(level).or_default().insert(class);
        }
        term_sets.extend(precedence_sets.into_values());

        // collect {set of terminals} that have same prefix-suffix-reduce_action in the production rules
        // so we can merge those terminals into one class
        // e.g.
        // consider the following state:
        //      A -> X x Y
        //      A -> X y Y
        //      A -> X z Y
        // here, we can group {x, y, z} into one class and merge them
        //      A -> X <class> Y
        let mut nonadjacent = Vec::new();
        for nonterm_def in self.nonterminals.iter() {
            let mut same_ruleset = BTreeMap::new();
            for (rule_idx, rule) in nonterm_def.rules.iter().enumerate() {
                for (token_idx, term_mapped) in rule.tokens.iter().enumerate() {
                    if let Symbol::Terminal(TerminalSymbol::Terminal(term)) = term_mapped.symbol {
                        let pure_action_key = match rule.reduce_action.as_ref() {
                            None => None,
                            Some(ReduceAction::Custom(_)) => {
                                term_sets.insert(BTreeSet::from([term]));
                                continue;
                            }
                            Some(ReduceAction::Identity(idx)) => {
                                Some(PureActionKey::Identity(*idx))
                            }
                            Some(ReduceAction::VecInit(idx)) => Some(PureActionKey::VecInit(*idx)),
                            Some(ReduceAction::VecPush { vec_idx, elem_idx }) => {
                                Some(PureActionKey::VecPush {
                                    vec_idx: *vec_idx,
                                    elem_idx: *elem_idx,
                                })
                            }
                            Some(ReduceAction::VecConcat) => Some(PureActionKey::VecConcat),
                            Some(ReduceAction::VecCollect) => Some(PureActionKey::VecCollect),
                            Some(ReduceAction::VecEmpty) => Some(PureActionKey::VecEmpty),
                            Some(ReduceAction::OptionSome(idx)) => {
                                Some(PureActionKey::OptionSome(*idx))
                            }
                            Some(ReduceAction::OptionNone) => Some(PureActionKey::OptionNone),
                            Some(ReduceAction::Tuple(indices)) => {
                                Some(PureActionKey::Tuple(indices.clone()))
                            }
                        };

                        // tokens before this token
                        let prefix = rule
                            .tokens
                            .iter()
                            .take(token_idx)
                            .map(|token| (token.symbol, &token.reduce_action_chains))
                            .collect::<Vec<_>>();
                        // tokens after this token
                        let suffix = rule
                            .tokens
                            .iter()
                            .skip(token_idx + 1)
                            .map(|token| (token.symbol, &token.reduce_action_chains))
                            .collect::<Vec<_>>();
                        let reduce_chains = &term_mapped.reduce_action_chains;
                        let prec = rule.prec.map(Located::into_value);
                        let dprec = rule.dprec.map_or(0, Located::into_value);
                        let shift_reduce_order = rule.shift_reduce_order;

                        if same_ruleset
                            .entry((
                                prefix,
                                suffix,
                                reduce_chains,
                                prec,
                                dprec,
                                shift_reduce_order,
                                pure_action_key,
                            ))
                            .or_insert_with(BTreeMap::new)
                            .insert(term, rule_idx)
                            .is_some()
                        {
                            // Duplicate alternatives are distinct outcomes.
                            return None;
                        }
                    }
                }
            }
            for group in same_ruleset.into_values() {
                term_sets.insert(group.keys().copied().collect());
                if group.len() > 1 {
                    let first = group.values().min().unwrap();
                    let last = group.values().max().unwrap();
                    if last - first + 1 != group.len() {
                        nonadjacent.push((&nonterm_def.rules, group));
                    }
                }
            }
        }

        let partition = |sets: &BTreeSet<BTreeSet<usize>>| {
            crate::partition::minimal_partition(sets.iter().map(|terms| terms.iter().copied()))
        };
        let mut term_partition = partition(&term_sets);
        if term_partition.len() == self.terminal_classes.len() {
            return Some(false);
        }

        // A merged class keeps just one representative production. Split it
        // wherever this could move a reduction past a competing alternative
        // of the same nonterminal and reverse DFS order. Refining a partition
        // cannot introduce new suffix matches, so one pass suffices.
        if !nonadjacent.is_empty() {
            let mut class = vec![0; self.terminal_classes.len()];
            for (id, terms) in term_partition.values().enumerate() {
                for &term in terms {
                    class[term] = id;
                }
            }
            let initial_sets = term_sets.len();
            for (rules, group) in nonadjacent {
                split_competing_alternatives(rules, group, &class, &mut term_sets);
            }
            if term_sets.len() != initial_sets {
                term_partition = partition(&term_sets);
                if term_partition.len() == self.terminal_classes.len() {
                    return Some(false);
                }
            }
        }

        // convert all terminals using terminal class
        // delete all rules that using non-first terminals in that class
        // e.g. delete
        //      A -> X y Y
        //      A -> X z Y
        // and convert x to class so that only
        //      A -> X <class> Y
        // remains
        let mut is_first_oldclass_in_newclass = Vec::new();
        is_first_oldclass_in_newclass.resize(self.terminal_classes.len(), false);

        let mut old_class_to_new_class = vec![0; self.terminal_classes.len()];

        let mut new_class_defs = Vec::with_capacity(term_partition.len());
        let mut new_term_class_id = vec![0; self.terminals.len()];
        let mut multiterm_counter = 0;
        for (new_class_id, (_setids, old_classes)) in term_partition.into_iter().enumerate() {
            let mut terms = Vec::new();
            // terms.len() != len because single terminal could be range-based optimized into multiple characters
            let mut len = 0;
            for &old_class in old_classes.iter() {
                for &term in &self.terminal_classes[old_class].terminals {
                    new_term_class_id[term] = new_class_id;
                    terms.push(term);

                    let name = &self.terminals[term].name;
                    len += name.count();
                }
                old_class_to_new_class[old_class] = new_class_id;
            }
            is_first_oldclass_in_newclass[old_classes[0]] = true;
            if len > 1 {
                multiterm_counter += 1;
            }
            let class_def = TerminalClassDefinition {
                terminals: terms,
                multiterm_counter,
                ranges: Vec::new(),
                data_used: old_classes
                    .iter()
                    .any(|&c| self.terminal_classes[c].data_used),
            };
            new_class_defs.push(class_def);
        }

        #[cfg(feature = "playground-bindings")]
        self.merge_sources(&old_class_to_new_class, &is_first_oldclass_in_newclass);
        self.terminal_class_id = new_term_class_id;
        self.terminal_classes = new_class_defs;
        self.other_terminal_class_id = self.terminal_class_id[self.other_terminal_index];
        // terminal class optimization ends

        let mut other_was_used = false;
        for nonterm in &mut self.nonterminals {
            let rules = std::mem::take(&mut nonterm.rules);
            let mut new_rules = Vec::new();
            for mut rule in rules {
                // check if this rule contains any terminal that is not the first terminal in the class
                let mut remove_this_rule = false;
                for token in &rule.tokens {
                    if let Symbol::Terminal(TerminalSymbol::Terminal(old_class)) = token.symbol {
                        if !is_first_oldclass_in_newclass[old_class] {
                            remove_this_rule = true;
                            break;
                        }
                    }
                }

                if remove_this_rule {
                    // this rule contains terminal that is not the first terminal in the class
                    // so remove this rule
                    // add to diags only if it was not auto-generated
                    if !nonterm.is_auto_generated() {
                        self.infos.push(Info::RedundantRuleRemoved {
                            rule_location: rule.location(),
                        });
                    }
                    continue;
                }

                // change any terminal to its class id

                //  - tokens in the rule
                for token in &mut rule.tokens {
                    if let Symbol::Terminal(TerminalSymbol::Terminal(old_class)) = token.symbol {
                        let new_class = old_class_to_new_class[old_class];
                        if new_class == self.other_terminal_class_id {
                            other_was_used = true;
                        }
                        token.symbol = Symbol::Terminal(TerminalSymbol::Terminal(new_class));
                    }
                }
                new_rules.push(rule);
            }
            nonterm.rules = new_rules;
        }

        self.other_used = other_was_used;
        Some(true)
    }

    /// Merge adjacent `char`/`u8` ranges inside each `TerminalClassDefinition`.
    pub(super) fn coalesce_terminal_ranges(&mut self) {
        if !(self.is_char || self.is_u8) {
            return;
        }

        for class in self.terminal_classes.iter_mut() {
            let mut ranges0 = class
                .terminals
                .iter()
                .filter_map(|&term_idx| {
                    if term_idx == self.other_terminal_index {
                        None
                    } else {
                        let name = &self.terminals[term_idx].name;
                        if let TerminalName::CharRange(start, last) = name {
                            Some((*start as u32, *last as u32))
                        } else {
                            unreachable!("terminal name should be char range");
                        }
                    }
                })
                .collect::<Vec<_>>();
            ranges0.sort();

            let mut ranges: Vec<(u32, u32)> = Vec::new();
            for (s, l) in ranges0 {
                match ranges.last_mut() {
                    Some((_, last)) if *last + 1 == s => {
                        *last = l;
                    }
                    _ => {
                        ranges.push((s, l));
                    }
                }
            }
            class.ranges = ranges;
        }
    }

    /// Emit `Info::TerminalsMerged` and `Warning::UnusedTerminals` diagnostics.
    pub(super) fn collect_terminal_merge_diagnostics(&mut self) {
        for (class_idx, class_def) in self.terminal_classes.iter().enumerate() {
            let len: usize = class_def
                .terminals
                .iter()
                .map(|term| self.terminals[*term].name.count())
                .sum();
            if len == 1 {
                continue;
            }
            self.infos.push(Info::TerminalsMerged { class_idx });
        }

        // if other terminals were not used, print warning about removing them
        let other_terminal_class = &self.terminal_classes[self.other_terminal_class_id];
        if !self.other_used && other_terminal_class.terminals.len() > 1 {
            self.warnings.push(Warning::UnusedTerminals {
                class_idx: self.other_terminal_class_id,
            });
        }
    }
}
