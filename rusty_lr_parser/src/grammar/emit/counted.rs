//! Recover a contiguous run of a single terminal class from a deterministic
//! LR table. Every check is local to a stack above an entry row. A failed
//! check leaves the ordinary emitter in control.
use super::{Grammar, tables::PackedTables};
use crate::grammar::StateRow;
use crate::nonterminal_info::ReduceAction;
use proc_macro2::{Ident, Literal, TokenStream};
use quote::quote;
use rusty_lr_core::TerminalSymbol::{self, Terminal};
use rusty_lr_core::parser::nonterminal::NonTerminalType;
use rusty_lr_core::parser::table::FoldAction;
use std::collections::{BTreeMap, BTreeSet};

#[cfg(test)]
mod tests;

type Key = TerminalSymbol<usize>;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Yield {
    Unit,
    Token,
    List,
}

type Stack = Vec<(usize, Yield)>;

enum Outcome {
    Miss,
    Shift,
    Return,
}

#[derive(Default)]
struct Region {
    rows: BTreeSet<usize>,
    helpers: BTreeSet<usize>,
}

// Maxima over derivations, treating each counted field as a boundary.
// "whole" is absent if every derivation crosses a boundary. Saturating
// avoids having to detect positive cycles separately.
#[derive(Clone, Copy, Default, PartialEq)]
struct Gap {
    whole: Option<u8>,
    left: u8,
    right: u8,
    longest: u8,
}

impl Gap {
    fn run(n: u8) -> Self {
        Self {
            whole: Some(n),
            left: n,
            right: n,
            longest: n,
        }
    }

    fn then(self, b: Self) -> Self {
        let add = |x: u8, y: u8| (x + y).min(3);
        Self {
            whole: self.whole.zip(b.whole).map(|(x, y)| add(x, y)),
            left: self.left.max(self.whole.map_or(0, |x| add(x, b.left))),
            right: b.right.max(b.whole.map_or(0, |y| add(self.right, y))),
            longest: self.longest.max(b.longest).max(add(self.right, b.left)),
        }
    }

    fn union(self, b: Self) -> Self {
        Self {
            whole: self.whole.max(b.whole),
            left: self.left.max(b.left),
            right: self.right.max(b.right),
            longest: self.longest.max(b.longest),
        }
    }
}

// Each entry may have a different continuation. The phase rows expose
// precisely the syntax queries supported at the current counter value.
#[derive(Clone, Debug)]
struct Field {
    entry: usize,
    key: usize,
    nt: usize,
    keep: bool,
    min: usize,
    max: usize,
    exit: usize,
    early: usize,
    open: usize,
    // Real lookaheads that complete the field but fail in this caller.
    // A failure after the return reports the caller's expected set.
    failed_returns: BTreeSet<usize>,
}

pub(super) struct Plan {
    fields: Vec<Field>,
    image: Vec<Option<usize>>,
    actions: Vec<u32>,
    gotos: Vec<u16>,
    accepting: Vec<usize>,
    pub(super) count: usize,
}

impl Grammar {
    // A different driver can be a loss on a separate alternative or
    // long uncounted prefix. Restrict it to streams of delimited fields.
    fn field_stream(&self, fields: &[Field], budget: &mut usize) -> Option<()> {
        use rusty_lr_core::Symbol;
        let mut gaps = vec![Gap::default(); self.nonterminals.len()];
        loop {
            let mut changed = false;
            for (i, n) in self.nonterminals.iter().enumerate() {
                if fields.iter().any(|f| f.nt == i) {
                    continue;
                }
                for rule in &n.rules {
                    *budget = budget.checked_sub(1 + rule.tokens.len())?;
                    let part = rule.tokens.iter().fold(Gap::run(0), |a, t| {
                        a.then(match t.symbol {
                            Symbol::Terminal(_) => Gap::run(1),
                            Symbol::NonTerminal(j) => gaps[j],
                        })
                    });
                    let joined = gaps[i].union(part);
                    changed |= joined != gaps[i];
                    gaps[i] = joined;
                }
            }
            if !changed {
                break;
            }
        }
        self.start_rule_names
            .iter()
            .all(|name| {
                let g = gaps[self.nonterminals_index[name.value()]];
                g.whole.is_none() && g.longest <= 2
            })
            .then_some(())
    }

    fn counted_helper(&self, nt: usize) -> bool {
        let n = &self.nonterminals[nt];
        matches!(n.nonterm_type, Some(NonTerminalType::Group))
            && n.root_location.is_some()
            && !n.protected
            && !n.ruletype_boxed
    }

    // Each value covers the input of its frame, in order. No user code,
    // including a bypassed unit action, may run in the region.
    fn counted_reduce(&self, rule: usize, s: &mut Stack, keep: bool) -> Option<usize> {
        let (lhs, i) = self.rule_id_to_indices(rule)?;
        if !self.counted_helper(lhs) {
            return None;
        }
        let r = &self.nonterminals[lhs].rules[i];
        if r.tokens.iter().any(|t| !t.reduce_action_chains.is_empty()) {
            return None;
        }
        let base = s.len().checked_sub(r.tokens.len())?;
        let (_, rest) = s.split_at(base);
        let all = |y| rest.iter().all(|t| t.1 == y);
        let result = match &r.reduce_action {
            None if !keep && all(Yield::Unit) => Yield::Unit,
            Some(ReduceAction::VecEmpty) if rest.is_empty() => Yield::List,
            Some(ReduceAction::VecInit(0)) if rest.len() == 1 && all(Yield::Token) => Yield::List,
            Some(ReduceAction::VecCollect) if all(Yield::Token) => Yield::List,
            Some(ReduceAction::VecConcat) if rest.len() == 2 && all(Yield::List) => Yield::List,
            Some(ReduceAction::Identity(0)) if rest.len() == 1 && all(Yield::List) => Yield::List,
            _ => return None,
        };
        let (from, _) = *s.get(base.checked_sub(1)?)?;
        let (_, g) = self.states[from]
            .shift_goto_map_nonterm
            .iter()
            .find(|e| e.0 == lhs)?;
        if (result == Yield::List) != keep || keep && !g.push {
            return None;
        }
        s.truncate(base);
        s.push((g.state, result));
        Some(lhs)
    }

    // Simulate just the private part of one lookahead. Reaching the
    // caller's stack without the completed field rejects the rewrite.
    fn counted_step(
        &self,
        f: &Field,
        stack: &mut Stack,
        key: Key,
        region: &mut Region,
        budget: &mut usize,
    ) -> Option<Outcome> {
        // Match the verifier's per-lookahead bound as well as the total
        // generation budget. Exceeding either keeps the original rows.
        for _ in 0..512 {
            *budget = budget.checked_sub(1)?;
            let state = stack.last()?.0;
            if state == f.entry || state == f.exit {
                return None;
            }
            let row = &self.states[state];
            // A chain is only supported as the mandatory initial run.
            if row.chain.is_some() {
                return None;
            }
            // expected_token also exposes nonterminal gotos. The projected
            // rows can omit private helpers, never a user's symbol.
            if region.rows.insert(state)
                && row
                    .shift_goto_map_nonterm
                    .iter()
                    .any(|(nt, _)| !self.counted_helper(*nt))
            {
                return None;
            }
            let incoming = if f.keep { Yield::Token } else { Yield::Unit };
            if let Some((_, g)) = row.shift_goto_map_term.iter().find(|(k, _)| *k == key) {
                if g.push != f.keep {
                    return None;
                }
                stack.push((g.state, incoming));
                return Some(Outcome::Shift);
            }
            let Some((_, rules)) = row.reduce_map.iter().find(|(k, _)| *k == key) else {
                return Some(Outcome::Miss);
            };
            let [rule] = rules.as_slice() else {
                return None;
            };
            let lhs = self.counted_reduce(*rule, stack, f.keep)?;
            if lhs == f.nt {
                if stack.len() != 2 || stack[1].0 != f.exit {
                    return None;
                }
                return Some(Outcome::Return);
            }
            region.helpers.insert(lhs);
        }
        None
    }

    fn counted_field(
        &self,
        mut f: Field,
        first: usize,
        region: &mut Region,
        budget: &mut usize,
    ) -> Option<Field> {
        let exit = &self.states[f.exit];
        let follows = keys(exit).collect::<BTreeSet<_>>();
        if !exit.shift_goto_map_nonterm.is_empty()
            || follows.is_empty()
            || follows.contains(&Terminal(f.key))
            || f.entry == f.exit
        {
            return None;
        }
        let mut stack = vec![
            (f.entry, Yield::Unit),
            (first, if f.keep { Yield::Token } else { Yield::Unit }),
        ];
        // Compression can have turned the required prefix into a single
        // chain. Replay each shift before exploring any possible exit.
        // Only the compile-time simulation needs the individual frames.
        if let Some(chain) = &self.states[first].chain {
            let len = chain.steps.len();
            if len >= 256 || first == f.entry || first == f.exit {
                return None;
            }
            *budget = budget.checked_sub(len)?;
            region.rows.insert(first);
            for (i, &(term, push)) in chain.steps.iter().enumerate() {
                if term != Terminal(f.key) || push != f.keep {
                    return None;
                }
                let dst = if i + 1 == len { chain.target } else { first };
                stack.push((dst, stack[1].1));
            }
        }
        for n in stack.len() - 1..=256 {
            let row = &self.states[stack.last()?.0];
            let mut exits = BTreeSet::new();
            let mut failed_returns = BTreeSet::new();
            let mut misses = Vec::new();
            for key in keys(row) {
                if key == Terminal(f.key) {
                    continue;
                }
                let mut branch = stack.clone();
                match self.counted_step(&f, &mut branch, key, region, budget)? {
                    Outcome::Shift => return None,
                    Outcome::Return => {
                        // A shared helper can reduce on a delimiter of a
                        // different caller. Preserve the eager return on
                        // that token. EOF uses the noncommitting planner.
                        if follows.contains(&key) {
                            exits.insert(key);
                        } else if let Terminal(k) = key {
                            failed_returns.insert(k);
                        }
                    }
                    Outcome::Miss => {
                        if matches!(key, Terminal(_)) {
                            misses.push(branch);
                        }
                    }
                }
            }
            if !exits.is_empty() {
                if exits != follows {
                    return None;
                }
                if f.min == 0 {
                    f.min = n;
                    f.failed_returns = failed_returns;
                } else if f.failed_returns != failed_returns {
                    return None;
                }
            } else if f.min != 0 || !failed_returns.is_empty() {
                return None;
            }
            let more = match self.counted_step(&f, &mut stack, Terminal(f.key), region, budget)? {
                Outcome::Return => return None,
                Outcome::Shift => true,
                Outcome::Miss => {
                    if f.min == 0 || f.min >= n {
                        return None;
                    }
                    if keys(row).any(|k| k == Terminal(f.key)) {
                        misses.push(stack.clone());
                    }
                    false
                }
            };
            // A syntax error after partial reductions exposes a different
            // stack to expected_token. Each alternative must still shift
            // the same class or return to the same caller on that class.
            for failed in misses {
                let mut shift = false;
                let mut returns = BTreeSet::new();
                for key in keys(&self.states[failed.last()?.0]) {
                    match self.counted_step(&f, &mut failed.clone(), key, region, budget)? {
                        Outcome::Shift if key == Terminal(f.key) => shift = true,
                        Outcome::Shift => return None,
                        Outcome::Return if follows.contains(&key) => {
                            returns.insert(key);
                        }
                        _ => {}
                    }
                }
                if shift != more || returns != exits {
                    return None;
                }
            }
            if !more {
                f.max = n;
                return Some(f);
            }
        }
        None
    }

    pub(super) fn counted_plan(&self) -> Option<Plan> {
        if !self.optimize
            || (!self.is_u8 && !self.is_char)
            || self.custom_location
            || crate::grammar::input::is_integer_range(&self.location_typename)
            || self.is_tokentype_boxed
            || self.error_used
            || self.layout != crate::parser::args::TableLayout::Auto
            || self.lookahead_savings != 0
            || self.states.len() > 255
            || self.terminal_classes.len() > 64
            || !self
                .nonterminals
                .iter()
                .enumerate()
                .any(|(nt, _)| self.counted_helper(nt))
            || self.use_payload_stack()
            || !matches!(self.table_plan().packed, PackedTables::Shared)
            || self.states.iter().any(|r| {
                r.shift_goto_map_term
                    .iter()
                    .any(|e| e.1.fold != FoldAction::None)
            })
        {
            return None;
        }
        let mut budget = 32768usize;
        let mut fields = Vec::new();
        let mut region = Region::default();
        for (entry, row) in self.states.iter().enumerate().skip(1) {
            if region.rows.contains(&entry) {
                continue;
            }
            for &(term, first) in &row.shift_goto_map_term {
                let Terminal(key) = term else { continue };
                for &(nt, go) in &row.shift_goto_map_nonterm {
                    // Also bound scans that reject a pair before simulation.
                    budget = budget.checked_sub(1)?;
                    if !self.counted_helper(nt) {
                        continue;
                    }
                    let keep = self.nonterminals[nt].ruletype.is_some();
                    if first.push != keep || keep && !go.push {
                        continue;
                    }
                    let f = Field {
                        entry,
                        key,
                        nt,
                        keep,
                        min: 0,
                        max: 0,
                        exit: go.state,
                        early: 0,
                        open: 0,
                        failed_returns: BTreeSet::new(),
                    };
                    let mut part = Region::default();
                    if let Some(field) = self.counted_field(f, first.state, &mut part, &mut budget)
                    {
                        fields.push(field);
                        region.rows.extend(part.rows);
                        region.helpers.extend(part.helpers);
                        break;
                    }
                    if budget == 0 {
                        return None;
                    }
                }
            }
        }
        if fields.is_empty() || fields.len() > 8 || region.rows.len() <= fields.len() * 2 {
            return None;
        }
        // Speed mode already specializes short continuations. Empty
        // fields can bypass the counter for an entire input. Branching
        // exits can also lose on short malformed records.
        if self.optimization == crate::Optimization::Speed
            && fields.iter().any(|f| {
                let mut follow = keys(&self.states[f.exit]);
                let key = follow.next().unwrap();
                follow.next().is_some()
                    || self.states[f.entry]
                        .reduce_map
                        .iter()
                        .any(|(k, _)| *k == key)
            })
        {
            return None;
        }
        self.field_stream(&fields, &mut budget)?;
        if fields.iter().any(|f| f.keep) {
            let lists = super::list::Lists::analyze(self, |_, _| {});
            if fields.iter().any(|f| lists.storage.contains_key(&f.nt))
                || region
                    .helpers
                    .iter()
                    .any(|nt| lists.storage.contains_key(nt))
            {
                return None;
            }
        }
        self.retain_shared_reductions(&mut region)?;
        self.compact_fields(fields, region)
    }

    // An empty field can reach some of the same unary reductions as
    // a nonempty one. Keep that ordinary path intact. For every live
    // reduction, retain every possible goto for its LHS. Only rows
    // with no outgoing shifts or gotos may be retained this way.
    fn retain_shared_reductions(&self, region: &mut Region) -> Option<()> {
        let mut incoming = vec![Vec::new(); self.nonterminals.len()];
        let mut pending = Vec::new();
        for (i, row) in self.states.iter().enumerate() {
            if !region.rows.contains(&i) {
                pending.extend(
                    row.reduce_map
                        .iter()
                        .flat_map(|(_, ids)| ids.iter().copied()),
                );
                for (nt, g) in &row.shift_goto_map_nonterm {
                    if region.rows.contains(&g.state) {
                        incoming[*nt].push(g.state);
                    }
                }
            }
        }
        while let Some(rule) = pending.pop() {
            let lhs = self.builder.rules[rule].rule.lhs;
            for q in incoming[lhs].drain(..) {
                if region.rows.remove(&q) {
                    let row = &self.states[q];
                    if !row.shift_goto_map_nonterm.is_empty() || !row.shift_goto_map_term.is_empty()
                    {
                        return None;
                    }
                    pending.extend(
                        row.reduce_map
                            .iter()
                            .flat_map(|(_, ids)| ids.iter().copied()),
                    );
                }
            }
        }
        Some(())
    }
}

fn keys(row: &StateRow) -> impl Iterator<Item = Key> + '_ {
    row.shift_goto_map_term
        .iter()
        .map(|e| e.0)
        .chain(row.reduce_map.iter().map(|e| e.0))
}

impl Grammar {
    fn compact_fields(&self, mut fields: Vec<Field>, region: Region) -> Option<Plan> {
        let mut count = 0;
        let image: Vec<_> = (0..self.states.len())
            .map(|q| {
                if region.rows.contains(&q) {
                    None
                } else {
                    count += 1;
                    Some(count - 1)
                }
            })
            .collect();
        // Keep all exterior rows. Only the entry shift and private
        // gotos may lead into a region. No surviving production may
        // request a removed goto, even via a shared predecessor.
        let mut starts = BTreeMap::new();
        let mut phases = BTreeMap::new();
        for f in &mut fields {
            let entry = image[f.entry]?;
            let exit = image[f.exit]?;
            let (early, open) = *phases
                .entry((f.key, exit, f.min, f.max, f.nt, &f.failed_returns))
                .or_insert_with(|| {
                    let open = count;
                    count += 1;
                    if f.min > 1 {
                        count += 1;
                        (count - 1, open)
                    } else {
                        (open, open)
                    }
                });
            f.early = early;
            f.open = open;
            starts.insert((entry, f.key), early);
        }
        if count + 4 > self.states.len() {
            return None;
        }
        let width = self.terminal_classes.len() + 2 + self.start_rule_names.len();
        let stride = self.nonterminals.len();
        let mut actions = vec![0; count * width];
        let mut gotos = vec![0; count * stride];
        let mut accepting = Vec::new();
        let shift = |q: usize, push: bool| (1u32 << 16) | ((push as u32) << 15) | q as u32;
        for (i, s) in self.states.iter().enumerate() {
            let Some(q) = image[i] else { continue };
            // All chains must be absorbed. Live chains would need the
            // same cursor as the counter and their own shift dispatch.
            if s.chain.is_some() {
                return None;
            }
            if s.shift_goto_map_term.is_empty()
                && s.reduce_map.is_empty()
                && s.shift_goto_map_nonterm.is_empty()
            {
                accepting.push(q);
            }
            for &(t, g) in &s.shift_goto_map_term {
                let k = self.terminal_index(t);
                let dest = match starts.get(&(q, k)) {
                    Some(&d) if matches!(t, Terminal(_)) && image[g.state].is_none() => d,
                    Some(_) => return None,
                    None => image[g.state]?,
                };
                actions[q * width + k] = shift(dest, g.push);
            }
            for &(nt, g) in &s.shift_goto_map_nonterm {
                if let Some(d) = image[g.state] {
                    gotos[q * stride + nt] = (d as u16) | ((g.push as u16) << 15);
                } else if !region.helpers.contains(&nt) || !fields.iter().any(|f| f.entry == i) {
                    return None;
                }
            }
            for (t, rs) in &s.reduce_map {
                let [id] = rs.as_slice() else { return None };
                let rule = &self.builder.rules[*id].rule;
                actions[q * width + self.terminal_index(*t)] = (1 << 31)
                    | ((rule.rhs.len() as u32) << 22)
                    | ((rule.lhs as u32) << 12)
                    | *id as u32;
            }
        }
        // The open row is a projection for single-token queries and
        // EOF. Only the generated driver executes an ordinary shift.
        for f in &fields {
            let src = image[f.exit]? * width;
            actions.copy_within(src..src + width, f.open * width);
            actions[f.open * width + f.key] = shift(f.open, f.keep);
            actions[f.early * width + f.key] = shift(f.open, f.keep);
        }
        Some(Plan {
            fields,
            image,
            actions,
            gotos,
            accepting,
            count,
        })
    }
}

impl Plan {
    pub(super) fn inline_prefix(&self) -> bool {
        self.fields.iter().any(|f| f.keep && f.min >= 3)
    }

    #[cfg(feature = "verification")]
    pub(super) fn evidence(&self) -> serde_json::Value {
        let fields = self
            .fields
            .iter()
            .map(|f| {
                serde_json::json!({
                    "entry": f.entry, "key": f.key, "nt": f.nt, "keep": f.keep,
                    "min": f.min, "max": f.max, "exit": f.exit,
                    "early": f.early, "openRow": f.open,
                    "failedReturns": f.failed_returns,
                })
            })
            .collect::<Vec<_>>();
        serde_json::json!({
            "fields": fields, "image": self.image, "actions": self.actions,
            "gotos": self.gotos, "accepting": self.accepting, "count": self.count
        })
    }

    pub(super) fn active(m: &TokenStream) -> TokenStream {
        // A runtime from before counted batches uses the original rows.
        // The target runtime owns the tree feature, not the host generator.
        quote! {
            impl Parser {
                const __COUNTED:bool={
                    #[allow(dead_code)]
                    trait Previous { const COUNTED_BATCH:bool=false; }
                    impl Previous for #m::parser::table::DirectTables {}
                    #m::parser::table::DirectTables::COUNTED_BATCH
                        && <#m::DefaultLocation as #m::Location>::IS_NOOP
                };
            }
        }
    }

    pub(super) fn direct(&self, m: &TokenStream, width: usize, stride: usize) -> TokenStream {
        let a = self.actions.iter().copied().map(Literal::u32_unsuffixed);
        let g = self.gotos.iter().copied().map(Literal::u16_unsuffixed);
        quote! {Some(#m::parser::table::DirectTables{
            width:#width,goto_width:#stride,actions:&[#(#a),*],gotos:&[#(#g),*],folds:&[]
        })}
    }

    pub(super) fn states(&self) -> TokenStream {
        let count = self.count;
        let ids = &self.accepting;
        quote! {
            &{
                let mut control=[StaticState::Ordinary;#count];
                #(control[#ids]=StaticState::Accept;)*
                control
            }
        }
    }

    pub(super) fn driver(
        &self,
        lut: &[usize],
        m: &TokenStream,
        names: &[Ident],
        terminal: &Ident,
    ) -> TokenStream {
        let mut groups = BTreeMap::new();
        for f in &self.fields {
            let key = (f.early, f.open);
            groups
                .entry(key)
                .or_insert_with(|| (f, Vec::new()))
                .1
                .push(self.image[f.entry].unwrap());
        }
        let mut arms = TokenStream::new();
        let mut failures = TokenStream::new();
        for (f, entries) in groups.into_values() {
            let min = f.min as u16;
            let max = f.max as u16;
            let exit = self.image[f.exit].unwrap();
            let key = f.key;
            let early = f.early;
            let open = f.open;
            let variant = &names[f.nt];
            if !f.failed_returns.is_empty() {
                let keys = &f.failed_returns;
                failures.extend(quote! {
                    (#open, #(#keys)|*) => {
                        *states.last_mut().unwrap()=I::from_usize_unchecked(#exit);
                        *offset=0;
                    }
                });
            }
            if !f.keep {
                // The discarded run has no effects between shifts. Hold the
                // cursor in a local and publish the row at the first delimiter,
                // the upper bound or the end of this chunk.
                // Match a single spelling of the required prefix. An alternate
                // spelling, partial match or generic iterator takes the loop.
                let spelling = lut.iter().position(|&k| k == key).filter(|_| min >= 3);
                let literal = spelling.map(|byte| {
                    let bytes = Literal::byte_string(&vec![byte as u8; min as usize - 1]);
                    quote! {
                        if first && input.skip_prefix(#m::parser::input::Prefix::Literal(#bytes)) != 0 {
                            n=#min;
                        }
                    }
                });
                arms.extend(quote! {
                    (#(#entries)|*|#early|#open,#key)=>{
                        let first=state!=#early && state!=#open;
                        if first {
                            values.push_value(Self::new_empty())?;
                            states.push_value(I::from_usize_unchecked(#early))?;
                        }
                        let before=if first {0} else {*offset};
                        let mut n=before+1;
                        #literal
                        let next=loop {
                            let next=input.next();
                            if n==#max || !matches!(next,Some((_,_,#key))) {
                                break next;
                            }
                            n+=1;
                        };
                        *consumed+=(n-before) as usize;
                        *offset=if n==#max {0} else {n};
                        state=if n==#max {#exit} else if n<#min {#early} else {#open};
                        *states.last_mut().unwrap()=I::from_usize_unchecked(state);
                        current=next.map(|(t,l,c)|(#m::TerminalSymbol::Terminal(t),l,c));
                        continue 'batch;
                    }
                });
                continue;
            }
            // Do not allocate for a short prefix below the minimum.
            // Every permitted exit, including EOF, sees a complete Vec.
            let update = if f.min >= 3 {
                let last = (min - 1).min(3);
                quote! {
                    let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                    if first {
                        values.push_value(Self::__Prefix([t;3]))?;
                    } else if *offset < #last {
                        let Self::__Prefix(xs)=values.last_mut().unwrap() else {unreachable!()};
                        xs[*offset as usize]=t;
                    } else if *offset == #last {
                        let Self::__Prefix(previous)=values.last().unwrap() else {unreachable!()};
                        let mut xs=Vec::new_in(*values.allocator());
                        for &x in &previous[..#last as usize] {
                            xs.push_value(x)?;
                        }
                        xs.push_value(t)?;
                        *values.last_mut().unwrap()=Self::#variant(xs);
                    } else {
                        let Self::#variant(xs)=values.last_mut().unwrap() else {unreachable!()};
                        xs.push_value(t)?;
                    }
                }
            } else if f.min > 1 {
                quote! {
                    let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                    if first {
                        values.push_value(Self::#terminal(t))?;
                    } else if *offset == 1 {
                        let Self::#terminal(previous)=values.last().unwrap() else {unreachable!()};
                        let mut xs=Vec::new_in(*values.allocator());
                        xs.push_value(*previous)?;
                        xs.push_value(t)?;
                        *values.last_mut().unwrap()=Self::#variant(xs);
                    } else {
                        let Self::#variant(xs)=values.last_mut().unwrap() else {unreachable!()};
                        xs.push_value(t)?;
                    }
                }
            } else {
                quote! {
                    let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                    if first {
                        let mut xs=Vec::new_in(*values.allocator());
                        xs.push_value(t)?;
                        values.push_value(Self::#variant(xs))?;
                    } else {
                        let Self::#variant(xs)=values.last_mut().unwrap() else {unreachable!()};
                        xs.push_value(t)?;
                    }
                }
            };
            arms.extend(quote! {
                (#(#entries)|*|#early|#open,#key)=>{
                    let first=state!=#early && state!=#open;
                    #update
                    if first {
                        states.push_value(I::from_usize_unchecked(#early))?;
                    }
                    let n=if first {1} else {*offset+1};
                    *offset=if n==#max {0} else {n};
                    state=if n==#max {#exit} else if n<#min {#early} else {#open};
                    *states.last_mut().unwrap()=I::from_usize_unchecked(state);
                    break;
                }
            });
        }
        let outer = self.fields.iter().any(|f| !f.keep).then(|| quote!('batch:));
        let commit = (!failures.is_empty()).then(|| {
            quote! {
                match (state,class) { #failures _ => {} }
            }
        });
        quote! {
            const COMPILED_BATCH:bool=Parser::__COUNTED;
            #[allow(unreachable_patterns,unused_assignments)]
            #[inline(always)]
            fn compiled_batch<I:#m::parser::table::Index,T:#m::parser::input::BatchInput<Item=(Self::Term,Self::Location,usize)>>(
                cursor:#m::parser::semantic_value::BinaryRun<'_,Self,I,T>,
                values:&mut Vec<Self,__RustyLRAllocator>,loc:&mut Vec<Self::Location,__RustyLRAllocator>,offset:&mut u16
            )->Result<(),#m::parser::Failure<(usize,Self::ReduceActionError)>>{
                let #m::parser::semantic_value::BinaryRun{states,tables,input,consumed,look}=cursor;
                let mut state=states.last().unwrap().into_usize();
                let mut current=look.take();
                #outer while let Some((term,l,class))=current {
                    loop {
                        match (state,class) {
                            #arms
                            _=>{}
                        }
                        let action=tables.actions[state*tables.width+class];
                        if action==0 {
                            #commit
                            *look=Some((term,l,class));
                            return Ok(());
                        }
                        *offset=0;
                        if action>>31==0 {
                            let #m::TerminalSymbol::Terminal(t)=term else{unreachable!()};
                            let v=if action&0x8000!=0 {Self::new_terminal(t,*values.allocator())?} else {Self::new_empty()};
                            values.push_value(v)?;
                            state=(action&0x7fff) as usize;
                            states.push_value(I::from_usize_unchecked(state))?;
                            break;
                        }
                        let len=((action>>22)&511) as usize;
                        let lhs=((action>>12)&1023) as usize;
                        let depth=states.len()-len;
                        let base=states[depth-1].into_usize();
                        let cell=tables.gotos[base*tables.goto_width+lhs];
                        let reduced=<Self::Location as #m::Location>::empty_after(::core::option::Option::None);
                        if let Err(e)=Self::reduce_action(values,loc,cell&0x8000!=0,(action&0xfff) as usize,&reduced){
                            *look=Some((term,l,class));
                            return Err(e.at(base));
                        }
                        state=(cell&0x7fff) as usize;
                        states.truncate(depth);
                        states.push_value(I::from_usize_unchecked(state))?;
                    }
                    *consumed+=1;
                    current=input.next().map(|(t,l,c)|(#m::TerminalSymbol::Terminal(t),l,c));
                }
                Ok(())
            }
        }
    }
}
