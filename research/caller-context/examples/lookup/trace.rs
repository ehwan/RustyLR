//! Record actual table probes of the ordinary DFS driver. Keep generated
//! semantic values, folds, start extraction and rule metadata intact.
use rusty_lr_core::parser::{
    Parser,
    nondeterministic::DfsContext,
    nonterminal::NonTerminal,
    semantic_value::{SemanticValue, StartExtractor, StreamStorage},
    table::{ChainStep, Index, ParserTables, RuleInfo, ShiftTarget, TermActionRef},
    terminalclass::TerminalClass,
};
use std::{cell::RefCell, marker::PhantomData};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Probe {
    pub state: u16,
    pub key: u16,
    pub goto: bool,
}

thread_local! {
    static LOG: RefCell<Vec<Probe>> = const { RefCell::new(Vec::new()) };
}

pub fn take() -> Vec<Probe> {
    LOG.take()
}

fn record(state: usize, key: usize, goto: bool) {
    LOG.with_borrow_mut(|log| {
        log.push(Probe {
            state: state.try_into().unwrap(),
            key: key.try_into().unwrap(),
            goto,
        })
    });
}

pub struct Recorded<P>(PhantomData<P>);

/// Keep the exact generated context type except for the table provider.
pub trait Record {
    type Context;
}

impl<P, D, S, I, const N: usize, const L: usize, Store> Record
    for DfsContext<P, D, S, I, N, L, Store>
where
    P: Parser<Term = D::Term, NonTerm = D::NonTerm, StateIndex = I> + 'static,
    D: SemanticValue,
    S: StartExtractor<D>,
    I: Index,
    Store: StreamStorage<D>,
{
    type Context = DfsContext<Recorded<P>, D, S, I, N, L, Store>;
}

// Leave DIRECT, defaults and batch continuations disabled to see the raw
// requests at the table interface. The timed replay does no instrumentation.
impl<P: Parser + 'static> Parser for Recorded<P> {
    const ERROR_USED: bool = P::ERROR_USED;
    const HAS_CONFLICTS: bool = P::HAS_CONFLICTS;
    const HAS_CHAINS: bool = P::HAS_CHAINS;
    const HAS_TERMINAL_FOLDS: bool = P::HAS_TERMINAL_FOLDS;
    type Term = P::Term;
    type NonTerm = P::NonTerm;
    type TermClass = P::TermClass;
    type StateIndex = P::StateIndex;
    type ReduceRules = P::ReduceRules;
    type Tables = Self;
    fn get_tables() -> &'static Self {
        &Self(PhantomData)
    }
    fn __assert_rusty_lr_parser_version_compatible() {
        P::__assert_rusty_lr_parser_version_compatible()
    }
}

impl<P: Parser> ParserTables for Recorded<P> {
    type TermClass = P::TermClass;
    type NonTerm = P::NonTerm;
    type StateIndex = P::StateIndex;
    type ReduceRules = P::ReduceRules;
    fn term_action(
        &self,
        state: usize,
        key: P::TermClass,
    ) -> Option<TermActionRef<'_, P::ReduceRules, P::StateIndex>> {
        record(state, key.to_usize(), false);
        P::get_tables().term_action(state, key)
    }
    fn shift_goto_nonterm(
        &self,
        state: usize,
        key: P::NonTerm,
    ) -> Option<ShiftTarget<P::StateIndex>> {
        record(state, key.to_usize(), true);
        P::get_tables().shift_goto_nonterm(state, key)
    }
    fn chain_step(
        &self,
        state: usize,
        offset: usize,
    ) -> Option<ChainStep<P::TermClass, P::StateIndex>> {
        P::get_tables().chain_step(state, offset)
    }
    fn is_accept(&self, state: usize) -> bool {
        P::get_tables().is_accept(state)
    }
    fn expected_shift_term(&self, state: usize) -> impl Iterator<Item = P::TermClass> + '_ {
        P::get_tables().expected_shift_term(state)
    }
    fn expected_shift_nonterm(&self, state: usize) -> impl Iterator<Item = P::NonTerm> + '_ {
        P::get_tables().expected_shift_nonterm(state)
    }
    fn expected_reduce_rule(&self, state: usize) -> impl Iterator<Item = impl Index> + '_ {
        P::get_tables().expected_reduce_rule(state)
    }
    fn rule(&self, rule: usize) -> &RuleInfo<P::NonTerm> {
        P::get_tables().rule(rule)
    }
    fn state_count(&self) -> usize {
        P::get_tables().state_count()
    }
    fn rule_count(&self) -> usize {
        P::get_tables().rule_count()
    }
}
