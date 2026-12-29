//! Bounded lookahead plans for a single exclusive stack segment.
//! All checks precede the first reduction. Returning None lets the caller
//! use the general planner with the original stack and user data.
use super::*;

// Reuse the rule and payload bits of the direct table encodings. The
// destination itself can be forgotten when the next reduction pops it.
#[derive(Clone, Copy)]
struct ReductionStep(u16);

impl ReductionStep {
    fn new(action: u32, target: u16) -> Self {
        Self((action as u16 & 0xfff) | (target & 0x8000))
    }
    fn rule(self) -> usize {
        (self.0 & 0xfff) as usize
    }
    fn push(self) -> bool {
        self.0 & 0x8000 != 0
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index,
    const MAX_REDUCE_RULES: usize,
    const LIST_FOLD_SLOTS: usize,
    Store: StreamStorage<Data>,
> Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>
{
    // The compiled driver validates each reduction against its continuation.
    // Stop before the first unproven lookahead so the recovery probe sees
    // the original stack and token. Never synthesize EOF at a chunk boundary.
    #[inline(always)]
    pub(super) fn compiled_prefix(
        &mut self,
        term: P::Term,
        location: Data::Location,
        input: &mut impl Iterator<Item = (P::Term, Data::Location)>,
        direct: &crate::parser::table::DirectTables,
    ) -> Result<
        Option<(P::Term, Data::Location)>,
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                P::TermClass,
                Data::Allocator,
            >,
        >,
    > {
        let (branch, top) = if P::ERROR_USED {
            // Recovery may immediately resume in the original branch. Keep
            // its node lookup and diagnostics on the normal path.
            let Some(branch) = self.active.as_mut() else {
                return Err(Failure::Syntax(
                    self.invalid_context_error(TerminalSymbol::Terminal(term), location),
                ));
            };
            let top = self.pool.node_mut(branch.node);
            (branch, top)
        } else {
            // Independent of the active-branch lookup, the deterministic
            // feed path addresses the root directly. A miss hands the
            // original token to the planner with no state changes.
            let root = NodeId::new(0);
            let Some(branch) = self.active.as_mut().filter(|b| b.node == root) else {
                return Ok(Some((term, location)));
            };
            (branch, self.pool.node_mut(root))
        };
        let classify = |(term, loc)| {
            let class = P::TermClass::from_term(&term).to_usize();
            (term, loc, class)
        };
        let (term, loc, class) = classify((term, location));
        let mut look = Some((TerminalSymbol::Terminal(term), loc, class));
        let cursor = crate::parser::semantic_value::BinaryRun::<Data, _, _> {
            states: &mut top.state_stack,
            tables: direct,
            user: &mut branch.userdata,
            input: &mut input.map(classify),
            consumed: &mut self.next_input_index,
            look: &mut look,
        };
        let result = Data::compiled_batch(
            cursor,
            &mut top.data_stack,
            &mut top.location_stack,
            &mut top.sub_offset,
        )
        .separate()?;
        self.buffer_start_index = self.next_input_index;
        if let Err((base, source)) = result {
            let (term, loc, _) = look.unwrap();
            return Err(Failure::Syntax(self.eager_error(
                term,
                loc,
                base,
                Some(source),
            )?));
        }

        Ok(look.map(|(term, loc, _)| {
            let TerminalSymbol::Terminal(t) = term else {
                unreachable!()
            };
            (t, loc)
        }))
    }

    // A reduce-first fork whose two alternatives shift immediately can
    // be validated without building a plan tree. Keep the original node
    // whole until the reduction accepts: a rejection leaves only the shift.
    pub(super) fn local_fork(
        &mut self,
        state: usize,
        class: P::TermClass,
        term: &TerminalSymbol<P::Term>,
        following: Option<&mut Preview<'_, P::TermClass>>,
    ) -> AllocResult<Option<Result<ShiftTarget<StateIndex>, ReduceFailure<Data::ReduceActionError>>>>
    where
        Data: Clone,
        Data::UserData: Clone,
    {
        let TermActionRef::ReduceThenShift(shift, rules) =
            (match self.tables.term_action(state, class) {
                Some(v) => v,
                None => return Ok(None),
            })
        else {
            return Ok(None);
        };
        let mut rules = rules.to_iter();
        if rules.len() != 1 {
            return Ok(None);
        }
        let rule = (match rules.next() {
            Some(v) => v,
            None => return Ok(None),
        })
        .into_usize();
        let info = self.tables.rule(rule);
        let branch = self.active.as_mut().unwrap();
        let node = branch.node;
        let top = self.pool.node_mut(node);
        let depth = match top.len().checked_sub(info.len) {
            Some(v) => v,
            None => return Ok(None),
        };
        let base = (match top.state_stack.get(match depth.checked_sub(1) {
            Some(v) => v,
            None => return Ok(None),
        }) {
            Some(v) => v,
            None => return Ok(None),
        })
        .into_usize();
        let goto = match self.tables.shift_goto_nonterm(base, info.lhs) {
            Some(v) => v,
            None => return Ok(None),
        };
        let TermActionRef::Shift(next) =
            (match self.tables.term_action(goto.state.into_usize(), class) {
                Some(v) => v,
                None => return Ok(None),
            })
        else {
            return Ok(None);
        };
        if let Some(ahead) = following {
            let keep_shift = Self::viable(self.tables, ahead, shift, 0);
            let keep_reduce = Self::viable(self.tables, ahead, next, 0);
            if keep_shift && !keep_reduce {
                return Ok(Some(Ok(shift)));
            }
            if keep_reduce && !keep_shift {
                top.state_stack.truncate(depth);
                let loc = Data::Location::new(core::iter::empty(), 0);
                return Ok(Some(
                    Self::apply_reduction(top, rule, goto, term, &mut branch.userdata, loc)
                        .separate()?
                        .map(|_| next)
                        .map_err(|source| ReduceFailure {
                            state: base,
                            source,
                        }),
                ));
            }
        }
        let mut trial_user = branch.userdata.clone();
        let loc = Data::Location::new(core::iter::empty(), 0);
        let trial = self.pool.trial_suffix(node, info.len)?;
        if Self::apply_reduction(
            self.pool.node_mut(trial),
            rule,
            goto,
            term,
            &mut trial_user,
            loc,
        )
        .separate()?
        .is_err()
        {
            self.pool.free_exclusive_node(trial);
            return Ok(Some(Ok(shift)));
        }
        self.pool.commit_trial(node, info.len, trial)?;
        self.pool.pin_node(node);
        branch.node = trial;
        self.checkpoints.push_checked(Checkpoint {
            node,
            userdata: core::mem::replace(&mut branch.userdata, trial_user),
            input_index: self.next_input_index,
            kind: CheckpointKind::PendingActions {
                remaining_reduces: ArrayVec::new(),
                pending_shift: Some(shift),
            },
        })?;
        Ok(Some(Ok(next)))
    }

    // Validate a short sequence of forced, nonempty reductions ending in
    // a plain shift. Each RHS consumes the preceding goto, so the original
    // stack supplies every base. A miss never mutates the branch.
    #[inline(always)]
    pub(super) fn local_path(
        direct: &crate::parser::table::DirectTables,
        top: &mut Node<Data, StateIndex>,
        user: &mut Data::UserData,
        class: P::TermClass,
        term: &TerminalSymbol<P::Term>,
        tables: &P::Tables,
        following: Option<P::TermClass>,
        discard: Option<usize>,
    ) -> AllocResult<Option<Result<ShiftTarget<StateIndex>, ReduceFailure<Data::ReduceActionError>>>>
    where
        Data::UserData: Clone,
    {
        let states = &mut top.state_stack;
        let mut depth = states.len();
        let mut state = (match states.last() {
            Some(v) => v,
            None => return Ok(None),
        })
        .into_usize();
        let mut steps = ArrayVec::<(ReductionStep, u16), 6>::new();
        let shift = loop {
            let action = direct.actions[state * direct.width + class.to_usize()];
            if action >> 16 == 1 {
                break ShiftTarget::new(
                    StateIndex::from_usize_unchecked((action & 0x7fff) as usize),
                    action & 0x8000 != 0,
                );
            }
            if action >> 31 == 0 {
                // A conflict may end a forced prefix. A shift wins outright
                // when each reduction would enter a compressed terminal chain
                // incompatible with the following real token.
                if !P::HAS_CONFLICTS || !P::HAS_CHAINS || action != 0 {
                    return Ok(None);
                }
                let next = match following {
                    Some(v) => v,
                    None => return Ok(None),
                };
                let cell = match tables.term_action(state, class) {
                    Some(v) => v,
                    None => return Ok(None),
                };
                let target = match cell.shift() {
                    Some(v) => v,
                    None => return Ok(None),
                };
                let rules = match cell.reduce() {
                    Some(v) => v,
                    None => return Ok(None),
                };
                if tables
                    .term_action(target.state.into_usize(), next)
                    .is_none()
                {
                    return Ok(None);
                }
                for rule in rules.to_iter() {
                    let info = tables.rule(rule.into_usize());
                    let origin = if info.len == 0 {
                        state
                    } else {
                        (match states.get(match depth.checked_sub(info.len + 1) {
                            Some(v) => v,
                            None => return Ok(None),
                        }) {
                            Some(v) => v,
                            None => return Ok(None),
                        })
                        .into_usize()
                    };
                    let dest = (match tables.shift_goto_nonterm(origin, info.lhs) {
                        Some(v) => v,
                        None => return Ok(None),
                    })
                    .state
                    .into_usize();
                    let step = match tables.chain_step(dest, 0) {
                        Some(v) => v,
                        None => return Ok(None),
                    };
                    if step.expected.to_usize() == class.to_usize()
                        && (step.next_offset == 0
                            || (match tables.chain_step(dest, step.next_offset as usize) {
                                Some(v) => v,
                                None => return Ok(None),
                            })
                            .expected
                            .to_usize()
                                == next.to_usize())
                    {
                        return Ok(None);
                    }
                }
                break target;
            }
            let len = ((action >> 22) & 511) as usize;
            if len == 0 || len >= depth {
                return Ok(None);
            }
            depth -= len - 1;
            let base = states[depth - 2].into_usize();
            let lhs = (action >> 12 & 0x3ff) as usize;
            let goto = direct.gotos[base * direct.goto_width + lhs];
            state = (goto & 0x7fff) as usize;
            (match steps
                .try_push((ReductionStep::new(action, goto), len as u16))
                .ok()
            {
                Some(v) => v,
                None => return Ok(None),
            });
        };
        if let Some(key) = discard {
            let target = shift.state.into_usize();
            if (P::HAS_CHAINS && tables.is_chain_state(target))
                || direct.actions[target * direct.width + key] != 0
            {
                return Ok(None);
            }
        }
        // Preserve the ordinary error-recovery snapshot and any observable
        // Clone/Drop effects. No snapshot is needed for a real terminal.
        let _snapshot = discard.map(|_| user.clone());
        let mut remaining = states.len();
        for &(step, len) in &steps {
            remaining -= len as usize - 1;
            let mut reduced = Data::Location::new(core::iter::empty(), 0);
            if let Err(source) = Data::reduce_action(
                &mut top.data_stack,
                &mut top.location_stack,
                step.push(),
                step.rule(),
                term,
                user,
                &mut reduced,
            )
            .separate()?
            {
                return Ok(Some(Err(ReduceFailure {
                    state: states[remaining - 2].into_usize(),
                    source,
                })));
            }
        }
        if !steps.is_empty() {
            states.truncate(depth);
            states[depth - 1] = StateIndex::from_usize_unchecked(state);
            top.sub_offset = 0;
        }
        Ok(Some(Ok(shift)))
    }

    // EOF consumes the entire context. Simulate on a bounded scratch
    // stack so epsilon productions work without growing the real state
    // stack. An invalid suffix must not run any user action.
    pub(super) fn short_eof(
        direct: &crate::parser::table::DirectTables,
        top: &mut Node<Data, StateIndex>,
        user: &mut Data::UserData,
    ) -> AllocResult<Option<Result<(), (usize, Option<Data::ReduceActionError>)>>> {
        // Borrow the original prefix instead of copying it on every
        // acceptance. Only simulated gotos need scratch storage.
        let mut prefix = top.state_stack.as_slice();
        let initial = (match prefix.last() {
            Some(v) => v,
            None => return Ok(None),
        })
        .into_usize();
        let mut state = initial;
        let mut extra = ArrayVec::<StateIndex, 12>::new();
        let mut actions = ArrayVec::<(ReductionStep, StateIndex), 12>::new();
        loop {
            let action = direct.actions[state * direct.width + P::TermClass::EOF.to_usize()];
            if action >> 16 == 1 {
                break;
            }
            if action == 0 {
                return Ok(Some(Err((initial, None))));
            }
            if action >> 31 == 0 {
                return Ok(None);
            }
            let len = (action >> 22 & 511) as usize;
            let base = if len < extra.len() {
                extra.truncate(extra.len() - len);
                *(match extra.last() {
                    Some(v) => v,
                    None => return Ok(None),
                })
            } else {
                prefix = &prefix[..(match prefix.len().checked_sub(len - extra.len()) {
                    Some(v) => v,
                    None => return Ok(None),
                })];
                extra.clear();
                *(match prefix.last() {
                    Some(v) => v,
                    None => return Ok(None),
                })
            };
            let lhs = (action >> 12 & 1023) as usize;
            let target = direct.gotos[base.into_usize() * direct.goto_width + lhs];
            state = (target & 0x7fff) as usize;
            (match extra.try_push(StateIndex::from_usize_unchecked(state)).ok() {
                Some(v) => v,
                None => return Ok(None),
            });
            (match actions
                .try_push((ReductionStep::new(action, target), base))
                .ok()
            {
                Some(v) => v,
                None => return Ok(None),
            });
        }
        for &(step, base) in &actions {
            let mut loc = Data::Location::new(core::iter::empty(), 0);
            if let Err(source) = Data::reduce_action(
                &mut top.data_stack,
                &mut top.location_stack,
                step.push(),
                step.rule(),
                &TerminalSymbol::Eof,
                user,
                &mut loc,
            )
            .separate()?
            {
                return Ok(Some(Err((base.into_usize(), Some(source)))));
            }
        }
        Ok(Some(Ok(())))
    }
}
