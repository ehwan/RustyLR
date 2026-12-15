//! Linear terminal-shift chain compression into `IntermediateChain` states.

use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::state::IntermediateState;

use super::Grammar;
use super::TerminalClass;

impl Grammar {
    /// Compress maximal acyclic chains of linear terminal-shift states
    /// (`s_1 --c1--> s_2 --c2--> ... --ck--> s_end`, `k >= 2`) into a single chain state `s_1`.
    pub(in crate::grammar) fn compress_linear_shift_chains(
        mut states: Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>>,
    ) -> Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>> {
        let n = states.len();
        if n <= 2 {
            return states;
        }

        let mut in_degree = vec![0usize; n];
        for state in &states {
            for &(_, target) in &state.shift_goto_map_term {
                in_degree[target.state] += 1;
            }
            for &(_, target) in &state.shift_goto_map_nonterm {
                in_degree[target.state] += 1;
            }
        }

        // States entered directly from state 0 via `VirtualStart` remain normal states so
        // `init_start_branch` stays untouched.
        let mut virtual_start_targets = vec![false; n];
        for &(_, target) in &states[0].shift_goto_map_term {
            virtual_start_targets[target.state] = true;
        }

        let is_linear: Vec<bool> = (0..n)
            .map(|s| {
                if s == 0 || virtual_start_targets[s] {
                    return false;
                }
                let st = &states[s];
                if st.shift_goto_map_term.len() != 1
                    || !st.shift_goto_map_nonterm.is_empty()
                    || !st.reduce_map.is_empty()
                {
                    return false;
                }
                let (term, target) = st.shift_goto_map_term[0];
                // Excluding `Error`, `Eof`, and `VirtualStart` (together with empty `reduce_map`)
                // guarantees chain states never accept `ERROR` or `EOF`, so panic-mode unwinding
                // always pops strictly past any active chain before stopping.
                // Also exclude transitions carrying a `FoldAction`, since `IntermediateChain`
                // steps do not carry fold metadata.
                matches!(term, TerminalSymbol::Terminal(_))
                    && target.state != s
                    && target.fold == rusty_lr_core::parser::table::FoldAction::None
            })
            .collect();

        // A linear node with `in_degree == 1` whose unique predecessor is also linear will be
        // absorbed as an interior node of its predecessor's chain (unless it belongs to a pure
        // cycle of `in_degree == 1` linear nodes).
        let mut has_linear_pred = vec![false; n];
        for s in 0..n {
            if is_linear[s] {
                let next = states[s].shift_goto_map_term[0].1.state;
                if is_linear[next] && in_degree[next] == 1 {
                    has_linear_pred[next] = true;
                }
            }
        }

        let mut visited = vec![false; n];
        let mut dropped = vec![false; n];
        let mut chains_to_apply: Vec<(usize, Vec<(TerminalSymbol<TerminalClass>, bool)>, usize)> =
            Vec::new();

        let collect_chain = |start: usize,
                             visited: &mut [bool],
                             dropped: &mut [bool],
                             chains_to_apply: &mut Vec<(
            usize,
            Vec<(TerminalSymbol<TerminalClass>, bool)>,
            usize,
        )>| {
            let mut chain_nodes = vec![start];
            visited[start] = true;
            let mut cur = start;
            loop {
                let next = states[cur].shift_goto_map_term[0].1.state;
                if !is_linear[next]
                    || in_degree[next] != 1
                    || visited[next]
                    || chain_nodes.len() >= u16::MAX as usize
                {
                    break;
                }
                visited[next] = true;
                chain_nodes.push(next);
                cur = next;
            }
            if chain_nodes.len() >= 2 {
                let target = states[*chain_nodes.last().unwrap()].shift_goto_map_term[0]
                    .1
                    .state;
                let steps = chain_nodes
                    .iter()
                    .map(|&s| {
                        let (term, t) = states[s].shift_goto_map_term[0];
                        (term, t.push)
                    })
                    .collect();
                for &interior in &chain_nodes[1..] {
                    dropped[interior] = true;
                }
                chains_to_apply.push((start, steps, target));
            }
        };

        // Pass 1: start from maximal acyclic chain heads.
        for s in 0..n {
            if is_linear[s] && !has_linear_pred[s] && !visited[s] {
                collect_chain(s, &mut visited, &mut dropped, &mut chains_to_apply);
            }
        }

        // Pass 2: guard against pure cycles of `in_degree == 1` linear nodes (or chains split at
        // the `u16::MAX` step bound).
        for s in 0..n {
            if is_linear[s] && !visited[s] {
                collect_chain(s, &mut visited, &mut dropped, &mut chains_to_apply);
            }
        }

        if chains_to_apply.is_empty() {
            return states;
        }

        for (head, steps, target) in chains_to_apply {
            states[head].shift_goto_map_term.clear();
            states[head].chain =
                Some(rusty_lr_core::parser::state::IntermediateChain { steps, target });
        }

        let keep: Vec<bool> = dropped.into_iter().map(|is_dropped| !is_dropped).collect();
        Self::compact_states(states, &keep)
    }
}
