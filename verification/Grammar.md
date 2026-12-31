# Grammar optimization certificates

An optimized certificate records one `grammar` trace between the two semantic liveness passes.
An invalid start or disabled optimization bypasses this stage. The source
snapshot follows the first liveness pass. Every pass is observed, even on an
early exit. Equal consecutive snapshots are omitted. The output after
compaction is mandatory, so truncating the list of changes still leaves a
target to check.

[The Lean checker](RustyLR/Grammar.lean) replays the following obligations.
An omitted optimization is allowed. A changed snapshot must justify its
entire difference from the preceding grammar.

* **Terminal classes.** Both directions of the partition must agree, with
  complete disjoint coverage, a valid fallback class and uniform precedence
  in each class. A merge must be a quotient of the previous partition.
  For each projected production, distinct old alternatives must cover the
  Cartesian product of old classes at every terminal occurrence. Counting
  distinct preimages and comparing with the product avoids enumerating
  missing combinations. The representative production sequence is checked
  exactly. Moving a reduction across a competing stack suffix is rejected.
* **Pruning.** Reachability starts at protected symbols, including the
  declared starts and merge targets. A separate least fixed point computes
  productivity. The checker recomputes the full surviving production list
  for each pass, including multiplicities.
* **Unit elimination.** Deleted nonterminals identify the proposed
  substitutions. Lean checks single-production, single-symbol shape,
  protection, precedence, ordering and nullable-context cycle guards. It
  infers the signature of each new helper from the original action, binding,
  type and earlier helpers. It then checks every surviving production and
  occurrence in order. Each replacement must name the correct symbol and
  run the expanded inner actions before the previous occurrence's helpers.
* **Compaction.** Only empty unprotected slots disappear. Lean renumbers
  every nonterminal reference and compares the complete resulting snapshot
  with the recorded output.

## Action timing and priority

Earlier liveness checks assumed the order and signatures of inlined
helpers. The grammar checker also examines how those helpers arose.
For each incoming symbol, it closes the corresponding group of LR items,
counting distinct occurrences and opening each nonterminal once. For
`A → B`, a context expecting `A` must have just one occurrence expecting
`B`. This prevents substitution from introducing competition that can
discard an alternative under `%dprec`. A substitution carrying actions,
including inherited ones, additionally requires a unique tail occurrence
of `A`. This guards against delaying a reduction past siblings, branching
or recovery. Actions reading `@$` stay in their original production.

## Normalization

[Normalization.lean](RustyLR/Normalization.lean) starts from the second
value pass, or the unoptimized grammar when optimization is disabled.
The trace
includes the ordered reductions in states with a self goto for each
mandatory expansion. Lean identifies the optional whose empty alternative
returns to that state. It checks that the value and location of the
occurrence are unused, excludes positional references and delayed actions,
and generates the present and absent variants, including repeated occurrences
and their remapped named inputs. A shared helper can retain unexpanded uses.

For [greedy and lazy choices](../SYNTAX.md#greedy-and-lazy-quantifiers),
reducing the original empty rule means skipping the item. In the expansion
a fresh empty rule before the item means taking it. Its preference reverses
the shift/reduce decision. The rule has no payload or location extent.
The checker rules out cycles of empty right sides by tracking the goto
and unchanged lookahead across any number of states. The generator
separately rejects more general cycles involving nonempty productions.

For each change from right to left recursion, replay checks the nonempty
base, list item, optional separator, value demand and action shapes.
The original and resulting LR item sets, including resolved conflicts,
constrain where a change is allowed. A reduction that could compete with
another action or change an error recovery point blocks the rewrite.
The entire result must match, including action text, bindings, location
reads, helper references, types and priorities. The LR builder must receive
the corresponding ordered left and right sides, precedence, priority and
shift/reduce preference.

## Early LR states

[Early.lean](RustyLR/Early.lean) takes the builder's rows as input.
Before reachability pruning, row numbers stay fixed.

* **Local order.** Check that surviving reductions in a cell have the same
  priority and appear in increasing production order in this grammar.
  Recompute the shift preference. The later table passes preserve this
  order. This does not establish that the original LR closure was complete.
* **Payloads and bypasses.** Recompute terminal payload demand from LR items.
  Walk each redirected edge through the original predecessor's gotos. Each
  skipped row must force a single unit reduction on every lookahead enabled
  by the destination, including EOF and recovery. A discarded value stays
  absent. An identity needs matching storage and boxing. Recovery shifts,
  merges and delayed actions cannot be bypassed.
* **Terminal folds.** Compare the bypass output with the input to pruning.
  Check the pattern action, rule number, stack width, payload and destination.
  For a separated append, walk the incoming edges back over the separators
  and check every possible caller of the list. The walk must preserve
  recovery points and return to the same list frame.
* **Emission.** Derive the live reduction mask from the pruned rows. Rebuild
  the retained helper list and rewrite the indices on used rules. Compare
  the entire grammar with the generator header. Unused productions keep
  their old indices and have no emitted reduction body.

## Proof boundary

`expand_execution` proves that successful expansion follows the inductive
child-before-parent reduction relation. `splice_execution` proves that a
helper sequence accepted by the occurrence check runs this chain before
its old consumer. The proof is parametric in the state and helper
interpreter. The interpreter can model synthesized values or absorb subsequent
actions after a failure.

[Values.lean](RustyLR/Values.lean) connects a successful backwards demand
walk to evaluation in forward order. `helpers_sound` preserves the first
error even when the result is dead. `reduction_sound` allows differences
in unused child values under the declared dependency assumptions.

`marker_choice` checks the local preference inversion. `continuation_sound`
proves that bypassing a forced row preserves the enabled continuations of
the destination. [Shortcuts.lean](RustyLR/Shortcuts.lean) proves payload
and extent properties for the unit and fold operations. The other checks
above are executable validations.
A proof that the LR context approximation suffices for all DFS and
recovery behavior remains open.

The emitter, snapshot boundaries, original grammar typing, Rust token
spelling and free-identifier analysis are trusted. For identity actions,
Lean checks that a required value exists. Rust aliases and coercions require
rustc. Source positions, diagnostic wording, allocator behavior, macro
expansion and range coalescing are outside this trace. LR items, conflict
resolution and the completeness of the submitted contexts are trusted.
A trace alone cannot authenticate its source or prove that later code
generation consumed the recorded output.

From this directory, `lake build RustyLR.Grammar` checks the unit proofs and
the embedded mutation guards. These include an incomplete terminal family,
a duplicate, a competing reduction, a mistyped helper, reordered helpers
and a delay past a sibling.
