//! Pure auto-generated pattern reduce-state folding (`FoldAction`).

use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::state::IntermediateState;

use super::Grammar;
use super::TerminalClass;
use crate::nonterminal_info::ReduceAction;

impl Grammar {
    /// Fold unambiguous reduce-only states belonging to pure
    /// auto-generated pattern rules (`VecInit`, `OptionSome`, `VecPush`, and valueless
    /// left-recursive `None`) directly into their incoming shift/goto transitions.
    /// GLR admits only verified valueless terminal repetitions.
    pub(in crate::grammar) fn fold_pattern_reduce_states(
        &self,
        states: &mut [IntermediateState<TerminalSymbol<TerminalClass>, usize>],
    ) {
        use rusty_lr_core::parser::table::{FoldAction, IntermediateShift};

        #[derive(Debug, Clone, Copy)]
        enum PatternFoldCandidate {
            Init {
                rule_id: u16,
                nonterm_idx: usize,
                elem_symbol: Symbol<TerminalSymbol<TerminalClass>, usize>,
            },
            InitEmpty {
                rule_id: u16,
                nonterm_idx: usize,
            },
            AppendLoop {
                rule_id: u16,
                nonterm_idx: usize,
                pop_extra: u8,
                elem_symbol: Symbol<TerminalSymbol<TerminalClass>, usize>,
            },
            AppendEmptyLoop {
                rule_id: u16,
                nonterm_idx: usize,
                pop_extra: u8,
            },
        }

        // 1. Identify unambiguous reduce-only states belonging to pure auto-generated patterns.
        let mut candidates: Vec<Option<PatternFoldCandidate>> = Vec::with_capacity(states.len());
        for state in states.iter() {
            if !state.shift_goto_map_term.is_empty()
                || !state.shift_goto_map_nonterm.is_empty()
                || state.reduce_map.is_empty()
            {
                candidates.push(None);
                continue;
            }

            let mut unique_rule: Option<usize> = None;
            let mut single_rule = true;
            for (_, rules) in &state.reduce_map {
                if rules.len() != 1 {
                    single_rule = false;
                    break;
                }
                match unique_rule {
                    None => unique_rule = Some(rules[0]),
                    Some(prev) if prev == rules[0] => {}
                    Some(_) => {
                        single_rule = false;
                        break;
                    }
                }
            }
            let Some(rule_id) = unique_rule.filter(|_| single_rule) else {
                candidates.push(None);
                continue;
            };
            let Ok(rule_id_u16) = u16::try_from(rule_id) else {
                candidates.push(None);
                continue;
            };

            let Some((nonterm_idx, local_rule_id)) = self.rule_id_to_indices(rule_id) else {
                candidates.push(None);
                continue;
            };
            let nonterm = &self.nonterminals[nonterm_idx];
            let rule = &nonterm.rules[local_rule_id];

            if (self.glr && !self.glr_left.contains(&nonterm_idx))
                || !nonterm.is_auto_generated()
                || rule
                    .tokens
                    .iter()
                    .any(|t| !t.reduce_action_chains.is_empty())
                || rule.prec.is_some()
                || rule.dprec.is_some()
                || rule.shift_reduce_order.is_some()
            {
                candidates.push(None);
                continue;
            }

            let candidate = match (&rule.reduce_action, nonterm.ruletype.is_some()) {
                (Some(ReduceAction::VecInit(0) | ReduceAction::OptionSome(0)), true)
                    if rule.tokens.len() == 1
                        && self.symbol_data_key(rule.tokens[0].symbol).is_some() =>
                {
                    Some(PatternFoldCandidate::Init {
                        rule_id: rule_id_u16,
                        nonterm_idx,
                        elem_symbol: rule.tokens[0].symbol,
                    })
                }
                (
                    Some(ReduceAction::VecPush {
                        vec_idx: 0,
                        elem_idx,
                    }),
                    true,
                ) if rule.tokens.len() >= 2
                    && *elem_idx + 1 == rule.tokens.len()
                    && rule.tokens[0].symbol == Symbol::NonTerminal(nonterm_idx)
                    && rule.tokens.len() - 2 <= u8::MAX as usize
                    && self
                        .symbol_data_key(rule.tokens[*elem_idx].symbol)
                        .is_some() =>
                {
                    Some(PatternFoldCandidate::AppendLoop {
                        rule_id: rule_id_u16,
                        nonterm_idx,
                        pop_extra: (rule.tokens.len() - 2) as u8,
                        elem_symbol: rule.tokens[*elem_idx].symbol,
                    })
                }
                (None, false)
                    if rule.tokens.len() == 1
                        && nonterm.nonterm_type
                            == Some(
                                rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft,
                            ) =>
                {
                    Some(PatternFoldCandidate::InitEmpty {
                        rule_id: rule_id_u16,
                        nonterm_idx,
                    })
                }
                (None, false)
                    if rule.tokens.len() >= 2
                        && rule.tokens[0].symbol == Symbol::NonTerminal(nonterm_idx)
                        && rule.tokens.len() - 2 <= u8::MAX as usize =>
                {
                    Some(PatternFoldCandidate::AppendEmptyLoop {
                        rule_id: rule_id_u16,
                        nonterm_idx,
                        pop_extra: (rule.tokens.len() - 2) as u8,
                    })
                }
                _ => None,
            };
            candidates.push(candidate);
        }

        if candidates.iter().all(Option::is_none) {
            return;
        }

        let valid_next_subset_of_la =
            |states: &[IntermediateState<TerminalSymbol<TerminalClass>, usize>],
             s_next: usize,
             s_r: usize|
             -> bool {
                let la = &states[s_r].reduce_map;
                let la_contains = |term: TerminalSymbol<TerminalClass>| {
                    la.binary_search_by_key(&term, |(t, _)| *t).is_ok()
                };
                states[s_next]
                    .shift_goto_map_term
                    .iter()
                    .all(|(t, _)| la_contains(*t))
                    && states[s_next]
                        .reduce_map
                        .iter()
                        .all(|(t, _)| la_contains(*t))
            };

        let state_handles_error =
            |states: &[IntermediateState<TerminalSymbol<TerminalClass>, usize>],
             s: usize|
             -> bool {
                states[s]
                    .shift_goto_map_term
                    .binary_search_by_key(&TerminalSymbol::Error, |(t, _)| *t)
                    .is_ok()
                    || states[s]
                        .reduce_map
                        .binary_search_by_key(&TerminalSymbol::Error, |(t, _)| *t)
                        .is_ok()
            };

        // 2. Build the reverse predecessor graph over pushing transitions.
        let mut pushing_preds: Vec<Vec<usize>> = vec![Vec::new(); states.len()];
        let mut pushing_edges_into: Vec<
            Vec<(
                usize,
                Symbol<TerminalSymbol<TerminalClass>, usize>,
                IntermediateShift<usize>,
            )>,
        > = vec![Vec::new(); states.len()];
        for (src, state) in states.iter().enumerate() {
            for &(term, target) in &state.shift_goto_map_term {
                if matches!(
                    target.fold,
                    FoldAction::None | FoldAction::Init { .. } | FoldAction::InitEmpty { .. }
                ) {
                    if !pushing_preds[target.state].contains(&src) {
                        pushing_preds[target.state].push(src);
                    }
                    pushing_edges_into[target.state].push((src, Symbol::Terminal(term), target));
                }
            }
            for &(nt, target) in &state.shift_goto_map_nonterm {
                if matches!(
                    target.fold,
                    FoldAction::None | FoldAction::Init { .. } | FoldAction::InitEmpty { .. }
                ) {
                    if !pushing_preds[target.state].contains(&src) {
                        pushing_preds[target.state].push(src);
                    }
                    pushing_edges_into[target.state].push((src, Symbol::NonTerminal(nt), target));
                }
            }
        }

        // 3. Pass 1: Fold `AppendLoop` / `AppendEmptyLoop` reduce-only states into self-loops.
        let mut append_rewrites: Vec<(usize, bool, usize, IntermediateShift<usize>)> = Vec::new();
        for s_prev in 0..states.len() {
            let check_append = |sym: Symbol<TerminalSymbol<TerminalClass>, usize>,
                                orig_target: IntermediateShift<usize>|
             -> Option<IntermediateShift<usize>> {
                if self.glr && !matches!(sym, Symbol::Terminal(_)) {
                    return None;
                }
                if orig_target.fold != FoldAction::None {
                    return None;
                }
                let s_r = orig_target.state;
                let (rule_id, nonterm_idx, pop_extra, is_valued) = match candidates[s_r]? {
                    PatternFoldCandidate::AppendLoop {
                        rule_id,
                        nonterm_idx,
                        pop_extra,
                        elem_symbol,
                    } => {
                        if !orig_target.push
                            || matches!(
                                sym,
                                Symbol::Terminal(
                                    TerminalSymbol::Error
                                        | TerminalSymbol::Eof
                                        | TerminalSymbol::VirtualStart(_)
                                )
                            )
                            || self.symbol_data_key(sym) != self.symbol_data_key(elem_symbol)
                        {
                            return None;
                        }
                        (rule_id, nonterm_idx, pop_extra, true)
                    }
                    PatternFoldCandidate::AppendEmptyLoop {
                        rule_id,
                        nonterm_idx,
                        pop_extra,
                    } => {
                        if matches!(
                            sym,
                            Symbol::Terminal(
                                TerminalSymbol::Error
                                    | TerminalSymbol::Eof
                                    | TerminalSymbol::VirtualStart(_)
                            )
                        ) {
                            return None;
                        }
                        (rule_id, nonterm_idx, pop_extra, false)
                    }
                    PatternFoldCandidate::Init { .. } | PatternFoldCandidate::InitEmpty { .. } => {
                        return None;
                    }
                };

                // Walk backwards `pop_extra` steps along unique pushing predecessors to `s_loop`.
                let mut intermediates = Vec::with_capacity(pop_extra as usize);
                let mut cur = s_prev;
                for _ in 0..pop_extra {
                    if cur == 0 || intermediates.contains(&cur) {
                        return None;
                    }
                    intermediates.push(cur);
                    let preds = &pushing_preds[cur];
                    if preds.len() != 1 {
                        return None;
                    }
                    cur = preds[0];
                }
                let s_loop = cur;
                if s_loop == 0 || s_loop == s_r || intermediates.contains(&s_loop) {
                    return None;
                }

                // Every state that can sit directly below `s_loop` on the stack must transition
                // on `nonterm_idx` back to `s_loop` with no fold (and `push == true` when valued).
                let loop_preds = &pushing_preds[s_loop];
                if loop_preds.is_empty() {
                    return None;
                }
                for &s_anc in loop_preds {
                    let loop_target = states[s_anc]
                        .shift_goto_map_nonterm
                        .binary_search_by_key(&nonterm_idx, |(nt, _)| *nt)
                        .ok()
                        .map(|idx| states[s_anc].shift_goto_map_nonterm[idx].1)?;
                    if loop_target.state != s_loop || loop_target.fold != FoldAction::None {
                        return None;
                    }
                    if is_valued && !loop_target.push {
                        return None;
                    }
                }

                // Verify that every pushing transition into `s_loop` places the exact expected
                // semantic value variant (`Vec` for `AppendLoop`, `Empty` for `AppendEmptyLoop`).
                let expected_loop_key = self.symbol_data_key(Symbol::NonTerminal(nonterm_idx));
                for &(_, edge_sym, edge_target) in &pushing_edges_into[s_loop] {
                    if edge_target.fold != FoldAction::None {
                        return None;
                    }
                    if is_valued {
                        if !edge_target.push || self.symbol_data_key(edge_sym) != expected_loop_key
                        {
                            return None;
                        }
                    } else if edge_target.push && self.symbol_data_key(edge_sym).is_some() {
                        return None;
                    }
                }

                // Exact lookahead equivalence: no terminal rejected by `s_r` may be accepted by `s_loop`.
                if !valid_next_subset_of_la(states, s_loop, s_r) {
                    return None;
                }

                // Panic-mode (`error`) unwinding check for popped intermediate states.
                if self.error_used && pop_extra > 0 {
                    let s_loop_shifts_error = states[s_loop]
                        .shift_goto_map_term
                        .binary_search_by_key(&TerminalSymbol::Error, |(t, _)| *t)
                        .is_ok();
                    if !s_loop_shifts_error
                        && intermediates
                            .iter()
                            .any(|&inter| state_handles_error(states, inter))
                    {
                        return None;
                    }
                }

                let new_target = if is_valued {
                    IntermediateShift::with_fold(
                        s_loop,
                        orig_target.push,
                        FoldAction::AppendLoop {
                            rule: rule_id,
                            pop_extra,
                        },
                    )
                } else {
                    IntermediateShift::with_fold(
                        s_loop,
                        false,
                        FoldAction::AppendEmptyLoop {
                            rule: rule_id,
                            pop_extra,
                        },
                    )
                };
                Some(new_target)
            };

            for (entry_idx, &(term, orig_target)) in
                states[s_prev].shift_goto_map_term.iter().enumerate()
            {
                if let Some(new_target) = check_append(Symbol::Terminal(term), orig_target) {
                    append_rewrites.push((s_prev, true, entry_idx, new_target));
                }
            }
            for (entry_idx, &(nt, orig_target)) in
                states[s_prev].shift_goto_map_nonterm.iter().enumerate()
            {
                if let Some(new_target) = check_append(Symbol::NonTerminal(nt), orig_target) {
                    append_rewrites.push((s_prev, false, entry_idx, new_target));
                }
            }
        }

        for (s_prev, is_term, entry_idx, new_target) in append_rewrites {
            if is_term {
                states[s_prev].shift_goto_map_term[entry_idx].1 = new_target;
            } else {
                states[s_prev].shift_goto_map_nonterm[entry_idx].1 = new_target;
            }
        }

        // 4. Pass 2: Fold length-1 `Init` (`VecInit`, `OptionSome`) and `InitEmpty`
        //    (valueless `PlusLeft` base rule) reduce-only states.
        //    Update live (non-terminal gotos before terminal shifts) so we never double-fold
        //    onto a `next_target` that already carries a `FoldAction`.
        for s_prev in 0..states.len() {
            let nonterm_len = if self.glr {
                0
            } else {
                states[s_prev].shift_goto_map_nonterm.len()
            };
            for entry_idx in 0..nonterm_len {
                let (nt, orig_target) = states[s_prev].shift_goto_map_nonterm[entry_idx];
                if orig_target.fold != FoldAction::None {
                    continue;
                }
                let s_r = orig_target.state;
                let (nonterm_idx, require_next_push, rewritten_push, fold_action) =
                    match candidates[s_r] {
                        Some(PatternFoldCandidate::Init {
                            rule_id,
                            nonterm_idx,
                            elem_symbol,
                        }) => {
                            if !orig_target.push
                                || nt == nonterm_idx
                                || self.symbol_data_key(Symbol::NonTerminal(nt))
                                    != self.symbol_data_key(elem_symbol)
                            {
                                continue;
                            }
                            (nonterm_idx, true, true, FoldAction::Init { rule: rule_id })
                        }
                        Some(PatternFoldCandidate::InitEmpty {
                            rule_id,
                            nonterm_idx,
                        }) => {
                            if nt == nonterm_idx {
                                continue;
                            }
                            (
                                nonterm_idx,
                                false,
                                false,
                                FoldAction::InitEmpty { rule: rule_id },
                            )
                        }
                        _ => continue,
                    };
                let Ok(next_idx) = states[s_prev]
                    .shift_goto_map_nonterm
                    .binary_search_by_key(&nonterm_idx, |(k, _)| *k)
                else {
                    continue;
                };
                let next_target = states[s_prev].shift_goto_map_nonterm[next_idx].1;
                if next_target.fold != FoldAction::None
                    || (require_next_push && !next_target.push)
                    || next_target.state == s_r
                {
                    continue;
                }
                if !valid_next_subset_of_la(states, next_target.state, s_r) {
                    continue;
                }
                states[s_prev].shift_goto_map_nonterm[entry_idx].1 =
                    IntermediateShift::with_fold(next_target.state, rewritten_push, fold_action);
            }

            let term_len = states[s_prev].shift_goto_map_term.len();
            for entry_idx in 0..term_len {
                let (term, orig_target) = states[s_prev].shift_goto_map_term[entry_idx];
                if orig_target.fold != FoldAction::None
                    || !matches!(term, TerminalSymbol::Terminal(_))
                {
                    continue;
                }
                let s_r = orig_target.state;
                let (nonterm_idx, require_next_push, rewritten_push, fold_action) =
                    match candidates[s_r] {
                        Some(PatternFoldCandidate::Init {
                            rule_id,
                            nonterm_idx,
                            elem_symbol,
                        }) => {
                            if !orig_target.push
                                || self.symbol_data_key(Symbol::Terminal(term))
                                    != self.symbol_data_key(elem_symbol)
                            {
                                continue;
                            }
                            (nonterm_idx, true, true, FoldAction::Init { rule: rule_id })
                        }
                        Some(PatternFoldCandidate::InitEmpty {
                            rule_id,
                            nonterm_idx,
                        }) => (
                            nonterm_idx,
                            false,
                            false,
                            FoldAction::InitEmpty { rule: rule_id },
                        ),
                        _ => continue,
                    };
                let Ok(next_idx) = states[s_prev]
                    .shift_goto_map_nonterm
                    .binary_search_by_key(&nonterm_idx, |(k, _)| *k)
                else {
                    continue;
                };
                let next_target = states[s_prev].shift_goto_map_nonterm[next_idx].1;
                if next_target.fold != FoldAction::None
                    || (require_next_push && !next_target.push)
                    || next_target.state == s_r
                {
                    continue;
                }
                if !valid_next_subset_of_la(states, next_target.state, s_r) {
                    continue;
                }
                states[s_prev].shift_goto_map_term[entry_idx].1 =
                    IntermediateShift::with_fold(next_target.state, rewritten_push, fold_action);
            }
        }
    }
}
