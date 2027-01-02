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

    // The compiled driver has already excluded conflicting cells.
    // Require the same reduction for every lookahead in this arm.
    fn reduction_on_keys(&self, state: usize, keys: &[usize]) -> Option<usize> {
        use rusty_lr_core::TerminalSymbol::Terminal;
        let row = &self.states[state];
        if row.chain.is_some() {
            return None;
        }
        let mut rule = None;
        for key in keys {
            let (_, rules) = row
                .reduce_map
                .iter()
                .find(|(t, _)| matches!(t, Terminal(_)) && self.terminal_index(*t) == *key)?;
            if *rule.get_or_insert(rules[0]) != rules[0] {
                return None;
            }
        }
        rule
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
        for (id, row) in self.states.iter().enumerate() {
            let Some(incoming) = ignored[id] else {
                continue;
            };
            let Some((_, go)) = row.shift_goto_map_nonterm.iter().find(|(k, _)| *k == nt) else {
                continue;
            };
            let Some((lhs, idx)) = self
                .reduction_on_keys(go.state, keys)
                .and_then(|id| self.rule_id_to_indices(id))
            else {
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

    fn run_ranges(
        &self,
        lut: &[usize],
        keys: &[usize],
        allow_unicode: bool,
    ) -> Option<TokenStream> {
        let other = self.other_terminal_class_id;
        let mut ranges = Vec::<(u8, u8)>::new();
        // For strings, enable scanning past UTF-8 only if every non-ASCII
        // scalar belongs to this loop. Never stop on a continuation byte.
        let unicode = self.is_char
            && allow_unicode
            && keys.contains(&other)
            && self
                .terminal_classes
                .iter()
                .enumerate()
                .all(|(k, c)| keys.contains(&k) || c.ranges.iter().all(|&(_, hi)| hi < 128));
        for b in 0..=255u8 {
            if lut
                .get(b as usize)
                .map_or(unicode, |key| keys.contains(key))
            {
                if let Some(r) = ranges.last_mut().filter(|r| r.1 as usize + 1 == b as usize) {
                    r.1 = b;
                } else {
                    ranges.push((b, b));
                }
            }
        }
        if !(1..=4).contains(&ranges.len()) {
            return None;
        }
        let entries = ranges.iter().map(|(l, h)| quote!((#l,#h)));
        Some(quote!(&[#(#entries),*]))
    }

    // An ignored right-recursive suffix can be omitted only if the next
    // real lookahead proves all the same reductions as empty_suffix.
    fn right_prefixes(
        &self,
        lut: &[usize],
        ignored: &[Option<usize>],
    ) -> std::collections::BTreeMap<usize, (Vec<usize>, TokenStream)> {
        use rusty_lr_core::{TerminalSymbol::Terminal, parser::table::FoldAction};
        use std::collections::BTreeMap;
        let m = &self.module_prefix;
        let mut result = BTreeMap::new();
        for (id, row) in self.states.iter().enumerate() {
            if ignored[id].is_none() || row.shift_goto_map_term.is_empty() {
                continue;
            }
            let mut nullable = BTreeMap::<usize, Vec<usize>>::new();
            for &(term, ref rules) in &row.reduce_map {
                let Terminal(key) = term else { continue };
                let Some((nt, i)) = self.rule_id_to_indices(rules[0]) else {
                    continue;
                };
                let rule = &self.nonterminals[nt].rules[i];
                if rule.tokens.is_empty() && rule.reduce_action.is_none() {
                    nullable.entry(rules[0]).or_default().push(key);
                }
            }
            for (rule, stops) in nullable {
                let (nt, _) = self.rule_id_to_indices(rule).unwrap();
                let suffix = self.empty_suffix(nt, &stops, ignored);
                if !suffix.contains(&id) {
                    continue;
                }
                // The scanner keeps the first shift pending. It can omit
                // more ignored shifts when the last row makes the same decision.
                // The forced N -> t N steps in empty_suffix are action-free.
                // The normal dispatcher still checks N -> empty on the
                // remaining stack, with the same caller below the suffix.
                let same_stop = |dest: usize| {
                    self.states[dest].reduce_map == row.reduce_map
                        || self.reduction_on_keys(dest, &stops) == Some(rule)
                };
                let mut keys = Vec::new();
                for &(term, shift) in &row.shift_goto_map_term {
                    let Terminal(key) = term else { continue };
                    if !shift.push
                        && shift.fold == FoldAction::None
                        && suffix.contains(&shift.state)
                        && self.states[shift.state].shift_goto_map_term == row.shift_goto_map_term
                        && same_stop(shift.state)
                    {
                        keys.push(key);
                    }
                }
                let Some(ranges) = self.run_ranges(lut, &keys, false) else {
                    continue;
                };
                let mut mask = [0u64; 4];
                for (b, k) in lut.iter().enumerate() {
                    if stops.contains(k) {
                        mask[b / 64] |= 1 << (b % 64);
                    }
                }
                if mask != [0; 4] {
                    let pattern = quote!(#m::parser::input::Prefix::Before(#ranges,&[#(#mask),*]));
                    result.insert(id, (suffix, pattern));
                    break;
                }
            }
        }
        result
    }

    // A chain is a sequence of unconditional shifts. Check one concrete
    // spelling per class; alternate spellings and partial matches resume
    // normally. The stack must still contain every original chain slot.
    fn literal_prefix(&self, dest: usize, lut: &[usize]) -> Option<TokenStream> {
        use rusty_lr_core::TerminalSymbol::Terminal;
        let chain = self.states[dest].chain.as_ref()?;
        let n = chain.steps.len();
        if !(2..=256).contains(&n) {
            return None;
        }
        let mut bytes = Vec::new();
        for &(term, push) in &chain.steps {
            let Terminal(k) = term else { return None };
            if push {
                return None;
            }
            bytes.push(lut.iter().position(|&key| key == k)? as u8);
        }
        let literal = proc_macro2::Literal::byte_string(&bytes);
        let target = chain.target;
        let m = &self.module_prefix;
        Some(quote! {
            if input.skip_prefix(#m::parser::input::Prefix::Literal(#literal)) != 0 {
                *consumed += #n;
                // The literal matched completely. Reserve both suffixes
                // before writing them, including the last transition.
                states.try_reserve(#n)?;
                values.try_reserve(#n)?;
                for _ in 1..#n {
                    states.push(I::from_usize_unchecked(#dest));
                }
                states.push(I::from_usize_unchecked(#target));
                for _ in 0..#n {
                    values.push(Self::new_empty());
                }
                state = #target;
                break;
            }
        })
    }

    // Intersect the actual classifier with the set of proven terminals.
    // In particular, the "other" class has no explicit ranges.
    pub(super) fn emit_byte_runs(
        &self,
        appends: &std::collections::BTreeMap<usize, TokenStream>,
    ) -> TokenStream {
        use rusty_lr_core::{TerminalSymbol::Terminal, parser::table::FoldAction};
        if !(self.is_u8 || self.is_char)
            // Range locations allow some folds but still need a location
            // for every token. Do not generate a scanner that cannot run.
            || super::super::input::is_integer_range(&self.location_typename)
            || self.custom_location
            || self.error_used
            || !self.merges.is_empty()
        {
            return TokenStream::new();
        }
        let m = &self.module_prefix;
        let lut = self.terminal_lut();
        // A discarded terminal needs only a self-loop. Collected elements
        // must also share the exact append rule and destination state.
        let mut ignored = TokenStream::new();
        let mut valued = TokenStream::new();
        for (state, row) in self.states.iter().enumerate() {
            let mut discard = Vec::new();
            let mut groups = std::collections::BTreeMap::<_, Vec<_>>::new();
            for &(term, shift) in &row.shift_goto_map_term {
                let Terminal(key) = term else { continue };
                match shift.fold {
                    FoldAction::AppendEmptyLoop { pop_extra: 0, .. }
                        if shift.state == state && !shift.push =>
                    {
                        discard.push(key)
                    }
                    FoldAction::AppendLoop { rule, pop_extra: 0 }
                        if shift.state == state && shift.push =>
                    {
                        groups
                            .entry((state, rule as usize, None))
                            .or_default()
                            .push(key)
                    }
                    FoldAction::AppendLoop { rule, pop_extra: 1 } if shift.push => {
                        // Start from the list state after append. Only use a real
                        // separator shift which goes straight back to this row.
                        for &(delim, next) in &self.states[shift.state].shift_goto_map_term {
                            let Terminal(k) = delim else {
                                continue;
                            };
                            if next.state != state || next.push || next.fold != FoldAction::None {
                                continue;
                            }
                            if let Some(b) = lut.iter().position(|x| *x == k) {
                                groups
                                    .entry((shift.state, rule as usize, Some(b as u8)))
                                    .or_default()
                                    .push(key);
                                break;
                            }
                        }
                    }
                    _ => {}
                }
            }
            if !discard.is_empty() {
                if let Some(r) = self.run_ranges(&lut, &discard, true) {
                    ignored.extend(quote!(#state => input.skip_run(#r),));
                }
            }
            for ((target, rule, sep), keys) in groups {
                let Some(apply) = appends.get(&rule) else {
                    continue;
                };
                let Some(r) = self.run_ranges(&lut, &keys, sep.is_none()) else {
                    continue;
                };
                let paired = sep.is_some();
                let (sep, iter) = match sep {
                    Some(b) => (
                        quote!(Some(#b)),
                        quote!(__bytes.iter().skip(1).step_by(2).copied()),
                    ),
                    None => (quote!(None), quote!(__bytes.iter().copied())),
                };
                let iter = if self.is_u8 {
                    iter
                } else if !paired {
                    quote!(::core::str::from_utf8(__bytes).unwrap().chars())
                } else {
                    quote!(#iter.map(char::from))
                };
                valued.extend(quote! {
                    (#target, #rule) => {
                        let (__bytes, __n) = input.take_run(#r, #sep);
                        if __n != 0 {
                            let __iter = #iter;
                            #apply
                        }
                        __n
                    }
                });
            }
        }
        if ignored.is_empty() && valued.is_empty() {
            return TokenStream::new();
        }
        // Keep each range set constant at its call site so the scanner can
        // inline the short scalar checks before setting up vector comparisons.
        let skip = (!ignored.is_empty()).then(|| {
            quote! {
                #[inline(always)]
                fn skip_ignored<T: #m::parser::input::BatchInput>(state: usize, input: &mut T) -> usize {
                    match state { #ignored _ => 0 }
                }
            }
        });
        let append = (!valued.is_empty()).then(|| {
            quote! {
                #[inline(always)]
                fn append_run<T: #m::parser::input::BatchInput>(
                    state: usize, rule: usize, values: &mut [Self], input: &mut T,
                ) -> #m::parser::allocation::AllocResult<usize> {
                    Ok(match (state, rule) { #valued _ => 0 })
                }
            }
        });
        quote! {
            const HAS_BYTE_RUNS: bool = true;
            #skip
            #append
        }
    }

    // Following a reduction of an optional field, the delimiter often
    // has a single possible shift. Keep the original goto on the stack
    // but avoid dispatching the same lookahead a second time.
    fn delimiter_shift(&self, target: Option<usize>, keys: &[usize]) -> Option<usize> {
        use rusty_lr_core::{TerminalSymbol::Terminal, parser::table::FoldAction};
        let cell = target?;
        let row = &self.states[cell & 0x7fff];
        if row.chain.is_some() {
            return None;
        }
        let mut dest = None;
        for &key in keys {
            let (_, g) = row
                .shift_goto_map_term
                .iter()
                .find(|(t, _)| matches!(t, Terminal(_)) && self.terminal_index(*t) == key)?;
            if g.push || g.fold != FoldAction::None || *dest.get_or_insert(g.state) != g.state {
                return None;
            }
        }
        dest
    }

    pub(super) fn emit_compiled_batch(
        &self,
        appends: &std::collections::BTreeMap<usize, TokenStream>,
        counts: &std::collections::BTreeMap<usize, (TokenStream, TokenStream)>,
        byte_runs: bool,
    ) -> TokenStream {
        use rusty_lr_core::{TerminalSymbol::Terminal, parser::table::FoldAction};
        use std::collections::BTreeMap;
        // A proven shift/reduction cycle or chain can also pay off in a
        // medium-sized scanner. Only keep the larger balanced driver when
        // such a path was actually emitted. Count each compressed step.
        let validate = self.error_used;
        let scan = (self.is_char || self.is_u8)
            && !self.error_used
            && !super::super::input::is_integer_range(&self.location_typename);
        let budget = match self.optimization {
            crate::Optimization::Speed => 8192,
            crate::Optimization::Balanced => 1024,
            _ => return TokenStream::new(),
        };
        let cells = self
            .states
            .iter()
            .map(|s| {
                s.shift_goto_map_term.len()
                    + s.reduce_map.len()
                    + s.chain.as_ref().map_or(0, |c| c.steps.len())
            })
            .sum::<usize>();
        if !self.optimize
            || self.custom_location
            || self.use_payload_stack()
            || super::super::input::is_integer_range(&self.location_typename)
            || !self.merges.is_empty()
            || self.states.len() > 256
            || cells > budget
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
        let mut block_rows = TokenStream::new();
        // Share source templates on larger machines. Expanding them at
        // compile time keeps rule IDs and goto targets constant for LLVM.
        // The compact reduction template has no continuation guards.
        let compact = scan && !validate && cells > 256;
        let mut prefixes = BTreeMap::new();
        let ignored = self.ignored_predecessors();
        let lut = if scan {
            self.terminal_lut()
        } else {
            Vec::new()
        };
        let right = if scan && !validate {
            self.right_prefixes(&lut, &ignored)
        } else {
            BTreeMap::new()
        };
        let mut has_prefixes = false;
        let mut loop_label = None;
        // An incremental caller can start inside a stack-neutral token
        // run. Skip its first transition before entering the full state
        // dispatch. Batch continuations still use the unrolled loop below.
        let mut ignored_runs = BTreeMap::<usize, Vec<usize>>::new();
        if !scan && !validate {
            for (id, row) in self.states.iter().enumerate() {
                if row.chain.is_some() {
                    continue;
                }
                for &(symbol, shift) in &row.shift_goto_map_term {
                    if matches!(symbol, Terminal(_))
                        && shift.state == id
                        && !shift.push
                        && matches!(shift.fold, FoldAction::AppendEmptyLoop { pop_extra: 0, .. })
                    {
                        ignored_runs
                            .entry(self.terminal_index(symbol))
                            .or_default()
                            .push(id);
                    }
                }
            }
        }
        let entry = (!ignored_runs.is_empty()).then(|| {
            let tests = ignored_runs
                .iter()
                .map(|(key, ids)| quote!((matches!(state,#(#ids)|*) && *class==#key)));
            quote! {
                if !::core::mem::needs_drop::<Self::Term>() && matches!(
                    current.as_ref(),Some((#m::TerminalSymbol::Terminal(_),_,class))
                    if #(#tests)||*) {
                    *consumed+=1;
                    let Some((t,l,c))=input.next() else {return Ok(())};
                    current=Some((#m::TerminalSymbol::Terminal(t),l,c));
                }
            }
        });
        // Bound the entry check to one small scanner loop, regardless
        // of how many lists the grammar contains.
        let mut list_entry = None;
        // In a token loop the next dispatch depends on the state. Commit
        // it before moving the payload. Either failed growth invalidates
        // the entire branch. No action runs between these two writes.
        let shift_pair = |value: &TokenStream, to: usize| {
            let data = quote!(values.push_value(#value)?;);
            let state = quote!(states.push_value(I::from_usize_unchecked(#to))?;);
            if entry.is_some() && !self.is_tokentype_boxed {
                quote!(#state #data)
            } else {
                quote!(#data #state)
            }
        };

        // Allow an initial and a recurring entry to scan immediately.
        // For widely shared loops (e.g. optional whitespace), put the
        // probe on the common loop to limit code growth.
        let mut entries = vec![0usize; self.states.len()];
        for row in &self.states {
            for (_, shift) in &row.shift_goto_map_term {
                if matches!(shift.fold, FoldAction::InitEmpty { .. }) {
                    entries[shift.state] += 1;
                }
            }
        }
        let fuse = !compact && (!scan || entries.iter().any(|&count| count != 0));
        // Cap the total number of predecessor patterns as well as the
        // search per cell. Exhaustion only leaves more work to the planner.
        let mut patterns_left = 1024usize;
        let shifted_value = |push: bool| {
            if push {
                quote!(Self::new_terminal(t, *values.allocator())?)
            } else {
                quote!(Self::new_empty())
            }
        };
        let miss = if compact {
            quote!(__miss!())
        } else {
            quote! {*look=Some((term,l,class));return Ok(())}
        };
        // A constant goto is valid only if the destination and payload
        // liveness agree at every origin of this nonterminal.
        let mut columns = vec![BTreeMap::<usize, Vec<usize>>::new(); self.nonterminals.len()];
        for (base, s) in self.states.iter().enumerate() {
            for &(n, g) in &s.shift_goto_map_nonterm {
                let dst = g.state | if g.push { 0x8000 } else { 0 };
                columns[n].entry(dst).or_default().push(base);
            }
        }
        let targets: Vec<_> = columns
            .iter()
            .map(|c| (c.len() == 1).then(|| *c.keys().next().unwrap()))
            .collect();
        // In a precedence ladder the goto often has just one exceptional
        // predecessor (after an operator). Replace the dependent table
        // load with one comparison, including the payload bit in both arms.
        let emit_goto = |lhs: usize, target: Option<usize>| {
            if let Some(dest) = target {
                return quote!(#dest);
            }
            let column = &columns[lhs];
            if column.len() == 2 {
                let mut entries = column.iter();
                let a = entries.next().unwrap();
                let b = entries.next().unwrap();
                let ((&alt, origins), (&common, _)) = if a.1.len() == 1 { (a, b) } else { (b, a) };
                if let &[origin] = origins.as_slice() {
                    return quote!((if base==#origin {#alt}else{#common}));
                }
            }
            quote!(tables.gotos[base*tables.goto_width+#lhs]as usize)
        };
        // Recovery needs the original stack. Start
        // from cells with an action and remove reductions whose goto
        // might lose this lookahead. Use every possible origin, even
        // ones unreachable below the current RHS.
        let mut proven = Vec::new();
        if validate {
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
                    let min_len = if scan { 3 } else { 2 };
                    if i == 0 && (min_len..=16).contains(&chain.steps.len()) {
                        let mut tail = TokenStream::new();
                        for (j, &(next_key, live)) in chain.steps.iter().enumerate().skip(1) {
                            let expected = self.terminal_index(next_key);
                            let (to, offset) = if j + 1 == chain.steps.len() {
                                (chain.target, 0)
                            } else {
                                (id, (j + 1) as u16)
                            };
                            let item = shift_pair(&shifted_value(live), to);
                            tail.extend(quote! {
                                *consumed+=1;
                                {
                                    let Some((t,l,class)) = input.next() else {return Ok(())};
                                    if class!=#expected {
                                        *look=Some((#m::TerminalSymbol::Terminal(t),l,class));
                                        return Ok(());
                                    }
                                    #item
                                    *offset=#offset;
                                }
                            });
                        }
                        let target = chain.target;
                        let first = shift_pair(&value, dest);
                        steps.extend(quote! {
                            (0,#key)=>{
                                {
                                    let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                                    #first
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
                            values.push_value(#value)?;
                            *offset=#next;
                            states.push_value(I::from_usize_unchecked(#dest))?;
                            state=#dest;
                            break;
                        }
                    });
                }
                rows.extend(quote!(#id=>match (*offset as usize,class){#steps _=>{#miss}},));
                continue;
            }
            let mut cases = TokenStream::new();
            let in_block = self.shift_block.is_some_and(|b| id >= b.first);
            let mut shifts = BTreeMap::<_, Vec<usize>>::new();
            for &(t, g) in &s.shift_goto_map_term {
                if !in_block && matches!(t, Terminal(_)) {
                    shifts
                        .entry((g.state, g.push, g.fold.to_packed()))
                        .or_default()
                        .push(self.terminal_index(t));
                }
            }
            for ((dest, push, fold), keys) in shifts {
                let value = shifted_value(push);
                let store = quote!(values.push_value(#value)?;);
                let shift = shift_pair(&value, dest);
                let more = match FoldAction::from_packed(fold) {
                    FoldAction::InitEmpty { .. } if entries[dest] > 2 => None,
                    FoldAction::InitEmpty { .. }
                    | FoldAction::AppendEmptyLoop { pop_extra: 0, .. }
                        if byte_runs =>
                    {
                        Some(quote! {
                            *consumed += Self::skip_ignored(#dest, input);
                        })
                    }
                    FoldAction::AppendLoop { rule, .. } if byte_runs => Some(quote! {
                        *consumed += Self::append_run(#dest, #rule as usize, values, input)?;
                    }),
                    _ => None,
                };
                // These are the same verified terminal folds as parser::fold.
                // A loop keeps the list state and removes the separator.
                let commit = match FoldAction::from_packed(fold) {
                    FoldAction::None | FoldAction::InitEmpty { .. } => quote!(#shift),
                    FoldAction::Init { rule } => {
                        quote!(#shift Self::fold_init(values,#rule as usize)?;)
                    }
                    FoldAction::AppendLoop { rule, pop_extra }
                        if push && appends.contains_key(&(rule as usize)) =>
                    {
                        let apply = &appends[&(rule as usize)];
                        quote! {
                            states.truncate(Vec::len(states)-#pop_extra as usize);
                            values.truncate(Vec::len(values)-#pop_extra as usize);
                            #apply
                        }
                    }
                    FoldAction::AppendLoop { rule, pop_extra } => {
                        quote! {
                            #store
                            states.truncate(Vec::len(states) - #pop_extra as usize);
                            Self::fold_append(values, #rule as usize, #pop_extra as usize)?;
                        }
                    }
                    FoldAction::AppendEmptyLoop { pop_extra, .. } => {
                        quote! {
                            states.truncate(Vec::len(states) - #pop_extra as usize);
                            values.truncate(Vec::len(values) - #pop_extra as usize);
                        }
                    }
                };
                // Once an iterator has entered a self-loop, it can consume
                // each matching token without dispatching on the state again.
                if !scan
                    && id == dest
                    && matches!(
                        FoldAction::from_packed(fold),
                        FoldAction::AppendEmptyLoop { pop_extra: 0, .. }
                            | FoldAction::AppendLoop { pop_extra: 0, .. }
                            | FoldAction::None
                    )
                {
                    loop_label = Some(quote!('tokens:));
                    // Unroll only a discarded, stack-neutral self-loop.
                    // Keep each iteration scoped: a token must be dropped
                    // before the next call to the iterator.
                    let steps = if matches!(
                        FoldAction::from_packed(fold),
                        FoldAction::AppendEmptyLoop { pop_extra: 0, .. }
                    ) {
                        4
                    } else {
                        1
                    };
                    let next = quote! {{
                        *consumed += 1;
                        let Some((t,l,class)) = input.next() else { return Ok(()) };
                        if !matches!(class,#(#keys)|*) {
                            current=Some((#m::TerminalSymbol::Terminal(t),l,class));
                            continue 'tokens;
                        }
                        #commit
                    }};
                    let steps = ::core::iter::repeat_n(&next, steps);
                    cases.extend(quote! {
                        #(#keys)|* => {
                            let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                            { #commit }
                            loop { #(#steps)* }
                        }
                    });
                    continue;
                }
                // A separated terminal list returns to its list state after
                // each element. Keep a matching ignored separator off both
                // stacks unless the chunk ends or the next element is absent.
                if !scan && push {
                    if let FoldAction::AppendLoop { rule, pop_extra: 1 } =
                        FoldAction::from_packed(fold)
                    {
                        let separators = self.states[dest]
                            .shift_goto_map_term
                            .iter()
                            .filter(|(key, g)| {
                                matches!(key, Terminal(_))
                                    && g.state == id
                                    && !g.push
                                    && g.fold == FoldAction::None
                            })
                            .map(|&(key, _)| self.terminal_index(key))
                            .collect::<Vec<_>>();
                        if let Some(apply) = appends
                            .get(&(rule as usize))
                            .filter(|_| !separators.is_empty())
                        {
                            loop_label = Some(quote!('tokens:));
                            cases.extend(quote! {
                                #(#keys)|* => {
                                    let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                                    { #commit }
                                    state=#dest;
                                    loop {
                                        *consumed+=1;
                                        let Some((sep,l,class))=input.next() else { return Ok(()) };
                                        if !matches!(class,#(#separators)|*) {
                                            current=Some((#m::TerminalSymbol::Terminal(sep),l,class));
                                            continue 'tokens;
                                        }
                                        *consumed+=1;
                                        let next=input.next();
                                        if !matches!(next,Some((_,_,#(#keys)|*))) {
                                            states.push_value(I::from_usize_unchecked(#id))?;
                                            values.push_value(Self::new_empty())?;
                                            state=#id;
                                            current=next.map(|(t,l,c)|(#m::TerminalSymbol::Terminal(t),l,c));
                                            continue 'tokens;
                                        }
                                        let (t,_,_)=next.unwrap();
                                        #apply
                                    }
                                }
                            });
                            continue;
                        }
                    }
                }
                let mut tail = None;
                let mut cycle = None;
                if scan && FoldAction::from_packed(fold) == FoldAction::None {
                    if let Some((suffix, pattern)) = right.get(&dest) {
                        // Probe only on entry. A missing stop at the end of a
                        // chunk must not cause rescanning on every shift.
                        if !suffix.contains(&id) {
                            tail = Some(quote!(*consumed += input.skip_prefix(#pattern);));
                        }
                    } else {
                        tail = self.literal_prefix(dest, &lut);
                    }

                    // S --item--> D --reduce L -> L item--> S. Only reduce
                    // with an actual next token. Keep the last item pending
                    // for EOF, a split or a different class. The reducer sees
                    // exactly the original lookahead, data and error origin.
                    if let Some(rule) = self.reduction_on_keys(dest, &keys) {
                        use rusty_lr_core::Symbol::NonTerminal;
                        let production = &self.builder.rules[rule].rule;
                        let lhs = production.lhs;
                        if matches!(production.rhs.as_slice(), [NonTerminal(n), _] if *n == lhs)
                            && targets[lhs] == Some(id | 0x8000)
                        {
                            if let Some(ranges) = self.run_ranges(&lut, &keys, true) {
                                // On a split inside L -> L item the pending item
                                // already occupies a slot. A reduction on the next
                                // item followed by its shift restores both states
                                // (id, dest). Only the payloads need updating.
                                // As for a normal shift, allocation failure
                                // invalidates the branch even after the action.
                                if !compact && list_entry.is_none() && !counts.contains_key(&rule) {
                                    list_entry = Some(quote! {
                                        if state == #dest && matches!(current.as_ref(),
                                            Some((#m::TerminalSymbol::Terminal(_), _, key)) if matches!(*key, #(#keys)|*))
                                        {
                                            let (term, l, class) = current.take().unwrap();
                                            let reduced = <Self::Location as #m::Location>::empty_after(::core::option::Option::None);
                                            if let Err(e) = Self::reduce_action(values, loc, true, #rule, &reduced) {
                                                // Both RHS states are present, unlike in the run below.
                                                let base = states[Vec::len(states) - 3].into_usize();
                                                *look = Some((term, l, class));
                                                return Err(e.at(base));
                                            }
                                            let #m::TerminalSymbol::Terminal(t) = term else { unreachable!() };
                                            #store
                                            *consumed += 1;
                                            current = input.next().map(|(t, l, c)| (#m::TerminalSymbol::Terminal(t), l, c));
                                        }
                                    });
                                }
                                let iter = if self.is_u8 {
                                    quote!(__bytes.iter().copied())
                                } else {
                                    quote!(::core::str::from_utf8(__bytes).unwrap().chars())
                                };

                                let ordinary = quote! {
                                    let (__bytes, _) = input.take_run(#ranges, None);
                                    for next in #iter {
                                        #store
                                        *consumed += 1;
                                        let term = #m::TerminalSymbol::Terminal(next);
                                        let base = states[Vec::len(states) - 2].into_usize();
                                        let reduced=<Self::Location as #m::Location>::empty_after(::core::option::Option::None);
                                        if let Err(e)=Self::reduce_action(values,loc,true,#rule,&reduced){
                                            *look=Some((term,l,class));return Err(e.at(base));
                                        }
                                        t = next;
                                    }
                                };
                                // Only a scalar may skip elements. Select the path
                                // before taking the run. Both keep the last token
                                // pending and commit each predecessor in order.
                                // Delay accessing the stack until a new token
                                // actually commits a predecessor.
                                let run = if let Some((accessor, slot)) =
                                    counts.get(&rule).filter(|_| push)
                                {
                                    quote! {
                                        if let Some(counter) = #accessor {
                                            let (__bytes,__n)=input.take_run(#ranges,None);
                                            if let Some(last)=#iter.next_back() {
                                                *counter(#slot) += __n;
                                                *consumed+=__n;
                                                t=last;
                                            }
                                        } else {
                                            #ordinary
                                        }
                                    }
                                } else {
                                    ordinary
                                };
                                cycle = Some(quote! { let mut t = t; #run });
                            }
                        }
                    }
                    has_prefixes |= tail.is_some() || cycle.is_some();
                    if compact && cycle.is_none() {
                        // The entry test above is per source state. Only
                        // shifts that passed it invoke the shared probe.
                        let probe = tail.map(|code| {
                            prefixes.insert(dest, code);
                            quote!(__prefix!(#dest);)
                        });
                        cases.extend(quote! {
                            #(#keys)|* => { __shift!(#dest,t,#value); #probe break; }
                        });
                        continue;
                    }
                }
                cases.extend(quote! {
                    #(#keys)|* =>{
                        let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                        #cycle
                        #commit #more #tail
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
                        // Recovery must keep the stack from before the first reduction.
                        if !validate || proven[id].contains(&key) {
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
                        // Compute the caller after all silent suffix
                        // reductions. Before touching either stack, prove
                        // the continuation from this effective depth.
                        cases.extend(quote! {
                            #(#keys)|* => {
                                let mut depth = Vec::len(states) - 1;
                                while matches!(states[depth-1].into_usize(),#(#suffix)|*) {
                                    depth -= 1;
                                }
                                let base=states[depth-1].into_usize();
                                #guards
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
                // An untyped epsilon without an action has no RHS to
                // inspect and always pushes an empty value. Its predecessor
                // is this very state, even for a context-dependent goto.
                let compact_rule = compact && guards.is_empty();
                if compact_rule
                    && len == 0
                    && self.nonterminals[nt].ruletype.is_none()
                    && self.nonterminals[nt].rules[r].reduce_action.is_none()
                {
                    if let Some((_, go)) =
                        s.shift_goto_map_nonterm.iter().find(|(lhs, _)| *lhs == nt)
                    {
                        let dest = go.state;
                        // Repeated opening delimiters can return to this
                        // very state. Both slots remain visible at a split.
                        let repeat = self.states[dest]
                            .shift_goto_map_term
                            .iter()
                            .filter_map(|&(t, shift)| {
                                if !matches!(t, Terminal(_))
                                    || shift.state != id
                                    || shift.push
                                    || shift.fold != FoldAction::None
                                {
                                    return None;
                                }
                                let key = self.terminal_index(t);
                                keys.contains(&key).then_some(key)
                            })
                            .collect::<Vec<_>>();
                        let repeat = (!repeat.is_empty()).then(|| {
                            quote! {
                                if matches!(class, #(#repeat)|*) {
                                    __shift!(#id,t,Self::new_empty());
                                    break;
                                }
                            }
                        });
                        cases.extend(quote! {
                            #(#keys)|* => {
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(#dest))?;
                                #repeat
                                #dest
                            }
                        });
                        continue;
                    }
                }
                // For an empty production the predecessor is this very
                // state. Keep compact rows uniform so the compiler can
                // share a common reduction across many incoming states.
                let target = if !compact_rule && len == 0 {
                    s.shift_goto_map_nonterm
                        .iter()
                        .find(|(lhs, _)| *lhs == nt)
                        .map(|(_, g)| g.state | if g.push { 0x8000 } else { 0 })
                } else {
                    targets[nt]
                };
                let goto = emit_goto(nt, target);
                // When all keys force the same second reduction, it
                // consumes the goto immediately. Elide that one state write
                // but run both actions with their original rejection states.
                // Recovery needs the intermediate stack for its guards.
                let mut prefix = TokenStream::new();
                let mut rule = rule;
                let mut len = len;
                let mut target = target;
                let mut goto = goto;
                if !validate && guards.is_empty() {
                    if let Some(next) =
                        target.and_then(|to| self.reduction_on_keys(to & 0x7fff, &keys))
                    {
                        let second = &self.builder.rules[next].rule;
                        if !second.rhs.is_empty() {
                            prefix = quote! {
                                let reduced=<Self::Location as #m::Location>::empty_after(::core::option::Option::None);
                                if let Err(e)=Self::reduce_action(values,loc,#goto&0x8000!=0,#rule,&reduced){
                                    let origin=states[Vec::len(states)-#len-1].into_usize();
                                    *look=Some((term,l,class));return Err(e.at(origin));
                                }
                            };
                            len += second.rhs.len() - 1;
                            rule = next;
                            let lhs = second.lhs;
                            target = targets[lhs];
                            goto = emit_goto(lhs, target);
                        }
                    }
                }
                if compact_rule {
                    cases.extend(quote! {
                        #(#keys)|* => {
                            #prefix
                            __reduce!(#rule,#len,base,#goto)
                        }
                    });
                    continue;
                }
                let delimiter = if fuse {
                    self.delimiter_shift(target, &keys)
                } else {
                    None
                };
                // A reduction of at least two symbols followed by a
                // proven delimiter shift fits in the consumed suffix.
                // Reuse the second state slot instead of regrowing it.
                let (update, finish) = if let (2.., Some(to)) = (len, delimiter) {
                    (
                        quote! {
                            states[depth]=I::from_usize_unchecked(dest);
                            states[depth+1]=I::from_usize_unchecked(#to);
                            states.truncate(depth+2);
                        },
                        quote! {
                            values.push_value(Self::new_empty())?;
                            state=#to;
                            break;
                        },
                    )
                } else {
                    let update = if len == 0 {
                        quote!(states.push_value(I::from_usize_unchecked(dest))?;)
                    } else {
                        quote!(states[depth]=I::from_usize_unchecked(dest);states.truncate(depth+1);)
                    };
                    let finish = delimiter
                        .map(|to| {
                            let shift = shift_pair(&quote!(Self::new_empty()), to);
                            quote! {
                                #shift
                                state=#to;
                                break;
                            }
                        })
                        .unwrap_or_else(|| quote!(dest));
                    (update, finish)
                };
                cases.extend(quote!{
                    #(#keys)|* =>{
                        #prefix
                        let depth=Vec::len(states)-#len;
                        let base=states[depth-1].into_usize();
                        #guards
                        let cell=#goto;
                        let reduced=<Self::Location as #m::Location>::empty_after(::core::option::Option::None);
                        if let Err(e)=Self::reduce_action(values,loc,cell&0x8000!=0,#rule,&reduced){
                            *look=Some((term,l,class));return Err(e.at(base));
                        }
                        let dest=cell&0x7fff;
                        #update
                        #finish
                    }
                });
            }
            if !cases.is_empty() {
                let mut fallback = miss.clone();
                if self.error_used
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
                            if Vec::len(states)>=2 && matches!(states[Vec::len(states)-2].into_usize(),#(#from)|*) {
                                *values.last_mut().unwrap()=Self::new_empty();
                                break;
                            }
                            #miss
                        };
                    }
                }
                let out = if in_block { &mut block_rows } else { &mut rows };
                out.extend(quote!(#id=>match class{#cases _=>{#fallback}},));
            }
        }
        // Share the shift arm of the scanner loops. Dispatch other classes
        // on the original state so each caller keeps its exact stop set.
        // Even at a chunk boundary both stacks keep the ordinary shift.
        if let Some(block) = self.shift_block {
            let first = block.first;
            let last = self.states.len() - 1;
            let low = block.low;
            let width = block.width;
            let advance = (width > 1).then(|| {
                quote! {
                    state=state-(state-#first)%#width+(class-#low);
                }
            });
            rows.extend(quote! {
                #first..=#last => {
                    if class.wrapping_sub(#low)<#width {
                        #advance
                        states.push_value(I::from_usize_unchecked(state))?;
                        values.push_value(Self::new_empty())?;
                        break;
                    }
                    match state { #block_rows _=>{#miss} }
                },
            });
        }

        if self.optimization == crate::Optimization::Balanced
            && scan
            && !has_prefixes
            && (!byte_runs || cells > 256)
        {
            return TokenStream::new();
        }
        let flag = (has_prefixes && !byte_runs).then(|| {
            quote!(
                const HAS_BYTE_RUNS: bool = true;
            )
        });
        let common = compact.then(|| {
            let probes = prefixes.into_iter().map(|(dest, code)| quote!((#dest)=>{{#code}};));
            // The terminal and predecessor names are macro arguments so
            // the expressions for a live value and a dynamic goto bind to
            // the local variables introduced by the same expansion.
            quote! {
                macro_rules! __miss { () => {{ *look=Some((term,l,class)); return Ok(()) }} }
                #[allow(unused_macros)]
                macro_rules! __shift {
                    ($dest:expr,$t:ident,$value:expr)=>{{
                        let #m::TerminalSymbol::Terminal($t)=term else{unreachable!()};
                        values.push_value($value)?;
                        states.push_value(I::from_usize_unchecked($dest))?;
                        state=$dest;
                    }}
                }
                #[allow(unused_macros)]
                macro_rules! __prefix { #(#probes)* () => {} }
                #[allow(unused_macros)]
                macro_rules! __reduce {
                    ($rule:expr,$len:expr,$base:ident,$cell:expr) => {{
                        let depth=Vec::len(states)-$len;
                        let $base=states[depth-1].into_usize();
                        let cell=$cell;
                        let reduced=<Self::Location as #m::Location>::empty_after(::core::option::Option::None);
                        if let Err(e)=Self::reduce_action(values,loc,cell&0x8000!=0,$rule,&reduced){
                            *look=Some((term,l,class));
                            return Err(e.at($base));
                        }
                        let dest=cell&0x7fff;
                        if $len==0 {
                            states.push_value(I::from_usize_unchecked(dest))?;
                        } else {
                            states[depth]=I::from_usize_unchecked(dest);
                            states.truncate(depth+1);
                        }
                        dest
                    }}
                }
            }
        });
        let input_trait = if byte_runs || has_prefixes {
            quote!(#m::parser::input::BatchInput)
        } else {
            quote!(Iterator)
        };
        quote! {
            #flag
            const COMPILED_BATCH:bool=true;
            #[inline(always)]
            #[allow(unreachable_code,unused_assignments)]
            fn compiled_batch<I:#m::parser::table::Index,T:#input_trait<Item=(Self::Term,Self::Location,usize)>>(
                cursor:#m::parser::semantic_value::BinaryRun<'_,Self,I,T>,
                values:&mut Vec<Self,__RustyLRAllocator>,loc:&mut Vec<Self::Location,__RustyLRAllocator>,offset:&mut u16
            )->Result<(),#m::parser::Failure<(usize,Self::ReduceActionError)>>{
                let #m::parser::semantic_value::BinaryRun{states,tables,input,consumed,look}=cursor;
                let mut state=states.last().unwrap().into_usize();
                // On a miss the ordinary driver must see the same lookahead.
                let mut current=look.take();
                #entry
                #list_entry
                #loop_label while let Some((term,l,class))=current { #common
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
