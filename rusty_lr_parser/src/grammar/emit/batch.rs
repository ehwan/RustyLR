//! State-specific eager dispatch for small deterministic parsers.
use super::Grammar;
use proc_macro2::TokenStream;
use quote::quote;

impl Grammar {
    // Generate exact LR cells for the deterministic batch loop.  Keep the
    // normal driver for EOF, unsupported transitions and error reporting.
    // Intersect incoming edge labels once, before examining reductions.
    // A chain exit or nonterminal goto cannot stand for an ignored shift.
    fn ignored_predecessors(&self) -> Vec<Option<usize>> {
        use rusty_lr_core::TerminalSymbol::Terminal;
        let mut edges = vec![None; self.states.len()];
        for src in &self.states {
            if let Some(chain) = &src.chain {
                edges[chain.target] = Some(None);
            }
            for (_, g) in &src.shift_goto_map_nonterm {
                edges[g.state] = Some(None);
            }
            for &(t, g) in &src.shift_goto_map_term {
                let label = match t {
                    Terminal(k) if !g.push && g.fold.rule().is_none() => Some(k),
                    _ => None,
                };
                let current = edges[g.state].get_or_insert(label);
                if *current != label {
                    *current = None;
                }
            }
        }
        edges.into_iter().map(Option::flatten).collect()
    }

    // After N -> empty, GOTO(s, N) may immediately require N -> t N.
    // Such a pair removes one terminal and reuses the same lookahead.
    // Mark only states where every incoming edge supplies that ignored
    // terminal and all matching lookaheads require this exact reduction.
    // We keep the original shifts so an input split or syntax error still
    // exposes the ordinary stack before the first reduction.
    fn empty_suffix(&self, nt: usize, keys: &[usize], ignored: &[Option<usize>]) -> Vec<usize> {
        use rusty_lr_core::{Symbol, TerminalSymbol::Terminal};
        let n = &self.nonterminals[nt];
        if self.error_used || n.ruletype.is_some() {
            return Vec::new();
        }
        let mut states = Vec::new();
        'origin: for (id, row) in self.states.iter().enumerate() {
            let Some(incoming) = ignored[id] else {
                continue;
            };
            let Some((_, go)) = row.shift_goto_map_nonterm.iter().find(|(k, _)| *k == nt) else {
                continue;
            };
            let dest = &self.states[go.state];
            if dest.chain.is_some() {
                continue;
            }
            let mut rule = None;
            for &key in keys {
                let Some((_, rules)) = dest
                    .reduce_map
                    .iter()
                    .find(|(t, _)| matches!(t, Terminal(_)) && self.terminal_index(*t) == key)
                else {
                    continue 'origin;
                };
                if *rule.get_or_insert(rules[0]) != rules[0] {
                    continue 'origin;
                }
            }
            let Some((lhs, idx)) = rule.and_then(|r| self.rule_id_to_indices(r)) else {
                continue;
            };
            if lhs != nt {
                continue;
            }
            let r = &n.rules[idx];
            let [a, b] = r.tokens.as_slice() else {
                continue;
            };
            let Symbol::Terminal(t @ Terminal(_)) = a.symbol else {
                continue;
            };
            if b.symbol != Symbol::NonTerminal(nt)
                || r.reduce_action.is_some()
                || r.tokens.iter().any(|t| !t.reduce_action_chains.is_empty())
            {
                continue;
            }
            if t == Terminal(incoming) {
                states.push(id);
            }
        }
        states
    }

    // At an error-recovering reduction, a state alone may not decide
    // whether the real lookahead survives. Inspect just the predecessor
    // states exposed by this production and subsequent nonempty reductions.
    // Each test reads the original stack; no action has run at this point.
    fn continuation_guard(
        &self,
        nt: usize,
        key: usize,
        proven: &[std::collections::BTreeSet<usize>],
        offset: usize,
        remaining: usize,
        budget: &mut usize,
        patterns_left: &mut usize,
    ) -> Option<TokenStream> {
        use rusty_lr_core::TerminalSymbol::Terminal;
        if remaining == 0 || *budget == 0 || *patterns_left == 0 {
            return None;
        }
        *budget -= 1;
        let mut ready = Vec::new();
        let mut pending = std::collections::BTreeMap::<_, Vec<usize>>::new();
        for (origin, row) in self.states.iter().enumerate() {
            let Some((_, g)) = row.shift_goto_map_nonterm.iter().find(|(n, _)| *n == nt) else {
                continue;
            };
            if proven[g.state].contains(&key) {
                ready.push(origin);
            } else if let Some((_, r)) = self.states[g.state]
                .reduce_map
                .iter()
                .find(|(t, _)| matches!(t, Terminal(_)) && self.terminal_index(*t) == key)
            {
                let (lhs, i) = self.rule_id_to_indices(r[0])?;
                let len = self.nonterminals[lhs].rules[i].tokens.len();
                if len > 0 {
                    pending.entry((lhs, len)).or_default().push(origin);
                }
            }
        }
        let patterns = ready.len() + pending.values().map(Vec::len).sum::<usize>();
        if patterns > *patterns_left {
            return None;
        }
        *patterns_left -= patterns;
        let mut cases = TokenStream::new();
        if !ready.is_empty() {
            cases.extend(quote!(#(#ready)|* =>true,));
        }
        for ((lhs, len), origins) in pending {
            if let Some(next) = self.continuation_guard(
                lhs,
                key,
                proven,
                offset + len - 1,
                remaining - 1,
                budget,
                patterns_left,
            ) {
                cases.extend(quote!(#(#origins)|* =>#next,));
            }
        }
        if cases.is_empty() {
            return None;
        }
        // A subsequent RHS of length n consumes the previous result
        // and n - 1 original slots. Unary steps reuse the same origin.
        let idx = offset + 1;
        let origin = if offset == 0 {
            quote!(base)
        } else {
            quote!(states[depth-#idx].into_usize())
        };
        Some(quote!(match #origin {#cases _=>false}))
    }

    pub(super) fn emit_compiled_batch(
        &self,
        appends: &std::collections::BTreeMap<usize, TokenStream>,
    ) -> TokenStream {
        use rusty_lr_core::{TerminalSymbol::Terminal, parser::table::FoldAction};
        use std::collections::BTreeMap;
        if !(self.optimization == crate::Optimization::Speed)
            || !self.optimize
            || self.use_payload_stack()
            || self.custom_location
            || !self.merges.is_empty()
            || self.states.len() > 256
            // Include the individual steps hidden by compressed states.
            || self.states.iter().map(|s| s.shift_goto_map_term.len() + s.reduce_map.len()
                 + s.chain.as_ref().map_or(0, |c| c.steps.len())).sum::<usize>() > 8192
            || self.states.iter().any(|s| {
                s.reduce_map
                    .iter()
                    .any(|(t, r)| r.len() != 1 || s.shift_goto_map_term.iter().any(|(k, _)| k == t))
            })
        {
            return TokenStream::new();
        }
        let m = &self.module_prefix;
        let mut rows = TokenStream::new();
        let ignored = self.ignored_predecessors();
        // Cap the total number of predecessor patterns as well as the
        // search per cell. Exhaustion only leaves more work to the planner.
        let mut patterns_left = 1024usize;
        let shifted_value = |push: bool| {
            if push {
                quote!(Self::new_terminal(t))
            } else {
                quote!(Self::new_empty())
            }
        };
        let miss = quote! {*look=Some((term,l,class));return Ok(())};
        // A constant goto is valid only if the destination and payload
        // liveness agree at every origin of this nonterminal.
        let mut targets = vec![None; self.nonterminals.len()];
        for s in &self.states {
            for &(n, g) in &s.shift_goto_map_nonterm {
                let dst = g.state | if g.push { 0x8000 } else { 0 };
                let old = targets[n].get_or_insert(dst);
                if *old != dst {
                    *old = usize::MAX;
                }
            }
        }
        // Recovery must be able to unwind the original stack. Start
        // from cells with an action and remove reductions whose goto
        // might lose this lookahead. Use every possible origin, even
        // ones unreachable below the current RHS.
        let mut proven = Vec::new();
        if self.error_used {
            use std::collections::BTreeSet;
            let mut destinations = vec![BTreeSet::new(); self.nonterminals.len()];
            for row in &self.states {
                let mut cells = BTreeSet::new();
                for &(nt, g) in &row.shift_goto_map_nonterm {
                    destinations[nt].insert(g.state);
                }
                for &(t, _) in &row.shift_goto_map_term {
                    if let Terminal(_) = t {
                        cells.insert(self.terminal_index(t));
                    }
                }
                for (t, _) in &row.reduce_map {
                    if let Terminal(_) = t {
                        cells.insert(self.terminal_index(*t));
                    }
                }
                proven.push(cells);
            }
            loop {
                let mut changed = false;
                for (i, row) in self.states.iter().enumerate() {
                    for (t, r) in &row.reduce_map {
                        let Terminal(_) = t else { continue };
                        let k = self.terminal_index(*t);
                        let nt = self.rule_id_to_indices(r[0]).unwrap().0;
                        if destinations[nt].is_empty()
                            || destinations[nt].iter().any(|&to| !proven[to].contains(&k))
                        {
                            changed |= proven[i].remove(&k);
                        }
                    }
                }
                if !changed {
                    break;
                }
            }
        }
        for (id, s) in self.states.iter().enumerate() {
            // A chain repeats the entry state until its last shift. Keep
            // every intermediate slot so streaming and EOF can resume.
            if let Some(chain) = &s.chain {
                // Enter a short literal directly when it starts in this
                // batch. A mismatch leaves the failing token untouched.
                // Retain the offset after each successful shift so a split
                // can resume at the original table entry.
                let mut steps = TokenStream::new();
                for (i, &(t, push)) in chain.steps.iter().enumerate() {
                    let key = self.terminal_index(t);
                    let (dest, next) = if i + 1 == chain.steps.len() {
                        (chain.target, 0)
                    } else {
                        (id, (i + 1) as u16)
                    };
                    let value = shifted_value(push);
                    if i == 0 && (3..=16).contains(&chain.steps.len()) {
                        let mut tail = TokenStream::new();
                        for (j, &(next_key, live)) in chain.steps.iter().enumerate().skip(1) {
                            let expected = self.terminal_index(next_key);
                            let (to, offset) = if j + 1 == chain.steps.len() {
                                (chain.target, 0)
                            } else {
                                (id, (j + 1) as u16)
                            };
                            let item = shifted_value(live);
                            tail.extend(quote! {
                                *consumed+=1;
                                {
                                    let Some((t,l,class)) = input.next() else {return Ok(())};
                                    if class!=#expected {
                                        *look=Some((#m::TerminalSymbol::Terminal(t),l,class));
                                        return Ok(());
                                    }
                                    values.push(#item);
                                    states.push(I::from_usize_unchecked(#to));
                                    *offset=#offset;
                                }
                            });
                        }
                        let target = chain.target;
                        steps.extend(quote! {
                            (0,#key)=>{
                                {
                                    let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                                    values.push(#value);
                                    states.push(I::from_usize_unchecked(#dest));
                                    *offset=#next;
                                }
                                #tail
                                state=#target;
                                break;
                            }
                        });
                        continue;
                    }
                    steps.extend(quote! {
                        (#i,#key)=>{
                            let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                            values.push(#value);
                            *offset=#next;
                            states.push(I::from_usize_unchecked(#dest));
                            state=#dest;
                            break;
                        }
                    });
                }
                rows.extend(quote!(#id=>match (*offset as usize,class){#steps _=>{#miss}},));
                continue;
            }
            let mut cases = TokenStream::new();
            let mut shifts = BTreeMap::<_, Vec<usize>>::new();
            for &(t, g) in &s.shift_goto_map_term {
                if matches!(t, Terminal(_)) {
                    shifts
                        .entry((g.state, g.push, g.fold.to_packed()))
                        .or_default()
                        .push(self.terminal_index(t));
                }
            }
            for ((dest, push, fold), keys) in shifts {
                let value = shifted_value(push);
                let store = quote!(values.push(#value););
                let push_state = quote!(states.push(I::from_usize_unchecked(#dest)););
                // These are the same verified terminal folds as parser::fold.
                // A loop keeps the list state and removes the separator.
                let commit = match FoldAction::from_packed(fold) {
                    FoldAction::None | FoldAction::InitEmpty { .. } => quote!(#store #push_state),
                    FoldAction::Init { rule } => {
                        quote!(#store #push_state Self::fold_init(values,#rule as usize);)
                    }
                    FoldAction::AppendLoop { rule, pop_extra }
                        if push && appends.contains_key(&(rule as usize)) =>
                    {
                        let apply = &appends[&(rule as usize)];
                        quote! {
                            states.truncate(states.len()-#pop_extra as usize);
                            values.truncate(values.len()-#pop_extra as usize);
                            #apply
                        }
                    }
                    FoldAction::AppendLoop { rule, pop_extra } => {
                        quote! {
                            #store
                            states.truncate(states.len() - #pop_extra as usize);
                            Self::fold_append(values, #rule as usize, #pop_extra as usize);
                        }
                    }
                    FoldAction::AppendEmptyLoop { pop_extra, .. } => {
                        quote! {
                            states.truncate(states.len() - #pop_extra as usize);
                            values.truncate(values.len() - #pop_extra as usize);
                        }
                    }
                };
                cases.extend(quote! {
                    #(#keys)|* =>{
                        let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                        #commit
                        state=#dest;
                        break;
                    }
                });
            }
            // Multiple terminal classes can enable the same production.
            // Share one action without widening its lookahead set.
            let mut reductions = BTreeMap::<_, Vec<usize>>::new();
            for (t, r) in &s.reduce_map {
                if matches!(t, Terminal(_)) {
                    reductions
                        .entry(r[0])
                        .or_default()
                        .push(self.terminal_index(*t));
                }
            }
            for (rule, keys) in reductions {
                let (nt, r) = self.rule_id_to_indices(rule).unwrap();
                let len = self.nonterminals[nt].rules[r].tokens.len();
                let mut guards = TokenStream::new();
                let keys = keys
                    .into_iter()
                    .filter(|&key| {
                        if !self.error_used || proven[id].contains(&key) {
                            return true;
                        }
                        if let Some(test) = self.continuation_guard(
                            nt,
                            key,
                            &proven,
                            0,
                            3,
                            &mut 8,
                            &mut patterns_left,
                        ) {
                            guards.extend(quote! {
                                if class==#key && !(#test) {#miss}
                            });
                            true
                        } else {
                            false
                        }
                    })
                    .collect::<Vec<_>>();
                if keys.is_empty() {
                    continue;
                }
                if len == 0 && self.nonterminals[nt].rules[r].reduce_action.is_none() {
                    let suffix = self.empty_suffix(nt, &keys, &ignored);
                    if suffix.contains(&id) {
                        cases.extend(quote! {
                            #(#keys)|* => {
                                let mut depth = states.len() - 1;
                                while matches!(states[depth-1].into_usize(),#(#suffix)|*) {
                                    depth -= 1;
                                }
                                let base=states[depth-1].into_usize();
                                let dest=tables.gotos[base*tables.goto_width+#nt]as usize & 0x7fff;
                                states[depth]=I::from_usize_unchecked(dest);
                                states.truncate(depth+1);
                                // The first discarded terminal already occupies
                                // an empty slot at the new result position.
                                values.truncate(depth+1);
                                dest
                            }
                        });
                        continue;
                    }
                }
                let goto = match targets[nt] {
                    Some(v) if v != usize::MAX => quote!(#v),
                    _ => quote!(tables.gotos[base*tables.goto_width+#nt]as usize),
                };
                let update = if len == 0 {
                    quote!(states.push(I::from_usize_unchecked(dest));)
                } else {
                    quote!(states[depth]=I::from_usize_unchecked(dest);states.truncate(depth+1);)
                };
                cases.extend(quote!{
                    #(#keys)|* =>{
                        let depth=states.len()-#len;
                        let base=states[depth-1].into_usize();
                        #guards
                        let cell=#goto;
                        let mut reduced=<Self::Location as #m::Location>::new(::std::iter::empty(),0);
                        if let Err(e)=Self::reduce_action(values,loc,cell&0x8000!=0,#rule,&term,user,&mut reduced){
                            *look=Some((term,l,class));return Err((base,e));
                        }
                        let dest=cell&0x7fff;
                        #update
                        dest
                    }
                });
            }
            if !cases.is_empty() {
                let mut fallback = miss.clone();
                if self.error_used
                    && !self.explicit_userdata
                    && s.reduce_map.iter().all(|(t, _)| {
                        !matches!(t, Terminal(_) | rusty_lr_core::TerminalSymbol::Error)
                    })
                    && !s
                        .shift_goto_map_term
                        .iter()
                        .any(|(t, _)| matches!(t, rusty_lr_core::TerminalSymbol::Error))
                {
                    let from = self
                        .states
                        .iter()
                        .enumerate()
                        .filter_map(|(i, row)| {
                            row.shift_goto_map_term
                                .iter()
                                .any(|(t, g)| {
                                    matches!(t, rusty_lr_core::TerminalSymbol::Error)
                                        && g.state == id
                                        && g.fold.rule().is_none()
                                })
                                .then_some(i)
                        })
                        .collect::<Vec<_>>();
                    if !from.is_empty() {
                        fallback = quote! {
                            if states.len()>=2 && matches!(states[states.len()-2].into_usize(),#(#from)|*) {
                                *values.last_mut().unwrap()=Self::new_empty();
                                break;
                            }
                            #miss
                        };
                    }
                }
                rows.extend(quote!(#id=>match class{#cases _=>{#fallback}},));
            }
        }

        quote! {
            const COMPILED_BATCH:bool=true;
            #[inline(always)]
            #[allow(unreachable_code,unused_assignments)]
            fn compiled_batch<I:#m::parser::table::Index,T:Iterator<Item=(Self::Term,Self::Location,usize)>>(
                cursor:#m::parser::semantic_value::BinaryRun<'_,Self,I,T>,
                values:&mut Vec<Self>,loc:&mut Vec<Self::Location>,offset:&mut u16
            )->Result<(),(usize,Self::ReduceActionError)>{
                let #m::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look}=cursor;
                let mut state=states.last().unwrap().into_usize();
                // On a miss the ordinary driver must see the same lookahead.
                let mut current=look.take();
                while let Some((term,l,class))=current {
                    loop{
                        state=match state{#rows _=>{#miss}};
                    }
                    *consumed+=1;
                    current=input.next().map(|(t,l,c)|(#m::TerminalSymbol::Terminal(t),l,c));
                }
                Ok(())
            }
        }
    }
}
