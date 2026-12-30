use super::*;
use crate::parser::nondeterministic::TokenEdit;

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = I>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    I: Index,
    const N: usize,
    const L: usize,
    Store: StreamStorage<Data>,
> Context<P, Data, Start, I, N, L, Store>
{
    /// Suggest one-token edits at a blocked lookahead (`repair` feature).
    ///
    /// Call **before** feeding the unexpected token. Pass the entire unconsumed
    /// input as `remaining`, including that token. An empty slice means EOF.
    /// Returns no edits if the context is consumed or any branch can shift
    /// the current lookahead, even if a Rust action would reject it.
    ///
    /// Each edit allows the grammar to shift the edited suffix through EOF
    /// on at least one branch. Deletion comes first when possible, followed
    /// by references to viable `insertions` in caller order, including duplicates.
    /// Supply concrete tokens such as delimiters. No values are synthesized
    /// from terminal classes. The result uses the context allocator.
    ///
    /// As in [`Self::can_feed`], this is a CFG query. It simulates saved
    /// alternatives without cloning semantic values or running reduce actions.
    /// It applies no edits and starts no recovery on the suffix. An action can
    /// still reject a suggested input. Each candidate may explore many stacks
    /// across the entire suffix, so prefer short inputs and a small vocabulary.
    ///
    /// # Panics
    ///
    /// Panics on allocation failure. See [`Self::try_cfg_repairs`].
    pub fn cfg_repairs<'a>(
        &self,
        remaining: &[P::Term],
        insertions: &'a [P::Term],
    ) -> Vec<TokenEdit<&'a P::Term>, Data::Allocator> {
        self.try_cfg_repairs(remaining, insertions)
            .expect("failed to simulate token edits")
    }

    /// Like [`Self::cfg_repairs`], reporting allocation failures without
    /// changing the search.
    pub fn try_cfg_repairs<'a>(
        &self,
        remaining: &[P::Term],
        insertions: &'a [P::Term],
    ) -> AllocResult<Vec<TokenEdit<&'a P::Term>, Data::Allocator>> {
        let mut edits = Vec::new_in(self.allocator);
        if self.is_invalid() {
            return Ok(edits);
        }

        // Replay each checkpoint only once. A viable lookahead on even one
        // alternative rules out a syntax error at this position.
        let lookahead = remaining
            .first()
            .map_or(P::TermClass::EOF, P::TermClass::from_term);
        let mut roots = Vec::new_in(self.allocator);
        if self.any_query_stack(|stack| {
            if self.simulate_lookahead(&mut stack.try_copy()?, lookahead, Query::CanShift)? {
                return Ok(true);
            }
            roots.push_checked(stack)?;
            Ok(false)
        })? {
            return Ok(edits);
        }

        // Classify the original input just once, regardless of how many
        // alternatives and insertion candidates share it.
        let mut suffix = Vec::new_in(self.allocator);
        if let Some((_, tail)) = remaining.split_first() {
            suffix.try_reserve(remaining.len())?;
            suffix.push(lookahead);
            suffix.extend(tail.iter().map(P::TermClass::from_term));
            if self.accepts_edit(&roots, suffix[1..].iter().copied())? {
                edits.push_checked(TokenEdit::Delete)?;
            }
        }
        for token in insertions {
            let class = P::TermClass::from_term(token);
            if self.accepts_edit(
                &roots,
                core::iter::once(class).chain(suffix.iter().copied()),
            )? {
                edits.push_checked(TokenEdit::Insert(token))?;
            }
        }
        Ok(edits)
    }

    fn accepts_edit(
        &self,
        roots: &[SimStack<I, Data::Allocator>],
        classes: impl Iterator<Item = P::TermClass>,
    ) -> AllocResult<bool> {
        let mut frontier = SimFrontier::new(self.allocator);
        for root in roots {
            frontier.insert(root.try_copy()?)?;
        }
        for class in classes {
            let mut next = SimFrontier::new(self.allocator);
            for mut stack in frontier.into_stacks() {
                self.simulate_lookahead(&mut stack, class, Query::Replay(&mut next))?;
            }
            if next.first.is_none() {
                return Ok(false);
            }
            frontier = next;
        }
        for mut stack in frontier.into_stacks() {
            if self.simulate_lookahead(&mut stack, P::TermClass::EOF, Query::CanShift)? {
                return Ok(true);
            }
        }
        Ok(false)
    }
}
