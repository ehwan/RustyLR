# Grammar optimization certificates

When a verifier is selected, [the emitter](../rusty_lr_parser/src/grammar/optimize/evidence.rs)
records one `grammar` trace between the two semantic liveness passes.
An invalid start or disabled optimization bypasses this stage. The source
snapshot follows the first liveness pass. Every pass is observed, even on an
early exit. Equal consecutive snapshots are omitted. The output after
compaction is mandatory, so truncating the list of changes still leaves a
target to check.

## Empty terminal sets

A terminal set with no members introduces a helper with no productions.
In every optimization mode, a separate `emptySets` record then precedes
the value passes or normalization. It contains the original snapshot.
The generator removes each production that references an undefined
symbol and repeats when a caller loses its last alternative. Lean starts
with all nonterminals defined and computes the greatest fixed point of
the production equations on booleans. This keeps nullable wrappers and
unrelated recursive definitions, including those with no finite yield
that can still win a conflict. Both the exact resulting snapshot and
the two language inclusions are checked.

## Optimization passes

[The Lean verifier](RustyLR/Grammar.lean) replays the following obligations.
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
  productivity. The verifier recomputes the full surviving production list
  for each pass, including multiplicities. Reachable productions with
  precedence or positive rule priority disable productivity pruning.
  Their conflict decisions can depend on an unproductive alternative.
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

### Production occurrence maps

[Generator.validate_origins](RustyLR/Generator.lean) checks each
[catalog transition](RustyLR/Origins.lean) during generation, before any
input to the generated parser is available. This also applies to ordinary
version 4 replay. The verifier derives the maps from the snapshots. There
are no new fields to supply.

* Check both directions between the LR rule number and the nonterminal's
  local alternative number, including the arity and the full production.
* For pruning, require a strictly increasing subsequence with matching
  production and duplicate rank. For a terminal quotient, partition the
  entire old catalog into nonempty families. Each member must have the
  projected key and its rank **before** projection. [The prefix-count
  proof](RustyLR/OccurrenceRanks.lean) justifies computing these ranks in
  one scan. Equal keys and equal ranks identify a unique slot.
* For optionals, enumerate the old alternative and its little-endian mask
  in forward expansion order and recheck the emitted production, including
  reindexed inputs. Equal expansions keep separate slots. For the remaining
  steps check the substitutions, markers, rotations, allowed action changes
  and compaction against the same catalogs used for restoration.

A [concrete tree](Paths.md#verify-the-original-grammar-tree) additionally needs
the actual children to choose a member of a terminal family. The verifier
proves the choice is unique when it matches. The catalog checks alone do
not establish a total, order-preserving bijection of all parses.

## Reads in reduce actions

[ActionReads.lean](RustyLR/ActionReads.lean) checks both the original and
emitted grammars, including generation with `%optimize none;`.
`Generator.validate_action_reads` establishes this for a successful
validation. [Values.lean](RustyLR/Values.lean) also checks the summaries
used by each value elimination pass.

* A generated action names the slots it consumes. For example, a tuple
  takes at least two values in increasing order. A push takes distinct
  slots for the vector and the item.
* For a Rust action, `input_iff` relates the reported value slots to the
  actual binding names and positional references in the read set. A
  location can be read without requiring the child's value. The required
  flag must agree with the permission to skip the action in the record.
* For simple expressions, `observed_inputs` and `observed_reads` relate the
  slots and the reads to names recovered from the serialized tokens. For
  example, removing `y` from both summaries of `{ (x, y) }` fails even
  if the output drops the payload for `y`. The scan distinguishes a
  binding from a field, a method or a qualified path. It accepts simple
  `let` initializers with names disjoint from grammar bindings.
  `required_of_observed` prevents skipping a call or index operation
  recognized by this scan.
* `required_of_mustRun` rules out skipping a recognized operation such
  as `?`, `return` or a macro invocation, even in some bodies where the
  names are opaque. This check examines the prefix before a quoted string.

These are necessary conditions on a v4 record. The scan can decline
quoted strings, complex patterns, shadowing and long expressions. In those
cases the name analysis still depends on the generator. Passing the checks
does not establish the meaning, purity or type of arbitrary Rust. Use
[an action contract](Actions.md) to check a result against a separate
specification for the selected path.

## Action timing and priority

Earlier liveness checks assumed the order and signatures of inlined
helpers. The grammar verifier also examines how those helpers arose.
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
Each [expansion](../rusty_lr_parser/src/grammar/verification/normalization.rs)
includes the production list and LR rows seen by the
builder with earlier choice markers stripped from right sides. Lean derives
the first optional whose empty alternative returns to the same state.
It checks that the value and location of the occurrence are unused, excludes
positional references and delayed actions, and generates the present and
absent variants with their remapped named inputs. A shared helper can
retain unexpanded uses. In particular, an inner `P?` stays intact in
the definition of `(P?)?` until the outer occurrence expands. Otherwise
one of the two empty derivations can disappear. An expansion exposes
at most one new child helper. With `n` original optionals, the trace
allows up to `n²` steps across their nested chains. The present child
must also be free of delayed actions, since moving one to the caller
could let a sibling run before a rejection.

For [greedy and lazy choices](../SYNTAX.md#greedy-and-lazy-quantifiers),
reducing the original empty rule means skipping the item. In the expansion
a fresh empty rule before the item means taking it. Its preference reverses
the shift/reduce decision. This marker has no payload or location extent.

* [Contexts](RustyLR/Contexts.lean) checks whether a consuming item can
  revisit its own choice or encounter recovery before its first shift.
  On the unmarked table it also identifies occurrences that could duplicate
  recovery, using stack reachability, nullable prefixes and first tokens.
* [Choices](RustyLR/Choices.lean) reconstructs the candidate grammar for
  each trial, including unsuccessful trials. Lean first tries the remaining
  markers together. On a discrepancy it replays the search for adjacent
  prefixes differing on that action, removes just one occurrence and tries
  again. It checks the renumbering of retained markers, the final table
  and the exact number of trials. An absent table, including a failed
  builder invocation, cannot justify a removal.
* [Actions](RustyLR/Actions.lean) compares ordinary actions from the
  augmented start in the unmarked and candidate tables. It resumes a
  parent only after a common child reduction on the same lookahead.
  Unproductive productions cannot witness completion. Their effects on
  conflict resolution remain in the supplied tables.
* [Cycles](RustyLR/Cycles.lean) checks zero-input cycles on candidate and
  selected tables, including both sides of a rotation. It uses reductions
  enabled on a fixed lookahead to build two graphs for unbounded stack
  growth and repeated replacement of the top nonterminal.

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

[LR.lean](RustyLR/LR.lean) independently constructs the automaton from
the recorded rules and precedence declarations. It checks the terminal
partition and the fallback index even with optimization disabled.
`starts_sound` shows that each declared start has a finite derivation.
The verifier validates augmented productions and computes FIRST sets,
nullability, LR(1) closure and successors. Lookahead masks are arbitrary
precision. The verifier applies rule priority before shift/reduce precedence
and compares item sets, labelled edges, ordered reductions and resolved
conflicts for every trial, including discarded marker choices.

The builder can combine equal cores only with matching labelled successors,
matching common reductions and identical conflicts on shifted terminals.
For example, with `%precedence 'b';`, `S: 'p' M 'b' | 'q' M 'c';`,
`M: 'm' N;` and `N: 'a' %prec 'b' | 'a' 'b';`, both contexts can shift
`b`. Only `pma` should also reduce on `b`. Comparing only the intersection
of reduction keys would introduce a conflict after `qma`.
`LR.joined_targets` checks both callers against the combined row.
A missing reduction on a non-shift terminal can still be filled from
another caller. A reduction may then precede a syntax error. Reconstruction
checks the builder's policy and does not prove language or action timing
equivalence to canonical LR(1). The later
[lookahead merge](README.md#lookahead-merging) operates on resolved tables.

[Early.lean](RustyLR/Early.lean) checks subsequent transformations of these
rows. Before reachability pruning, row numbers stay fixed.

* **Local order.** Surviving ordinary reductions in one cell must agree
  on priority. Without markers, check increasing production IDs. In a cell
  with markers, check four groups in order — ordinary reduce-first rules,
  greedy markers, remaining ordinary rules and lazy markers. Within a group
  check increasing IDs. Recompute the shift preference from explicit
  ordinary preferences when present, otherwise from markers. A reduce-first
  preference wins within the selected group. Later table passes preserve
  this order.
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

## Syntax recognition

For a complete certificate, [validate_sound](RustyLR/Generator.lean) connects two
statements about the same declared starts and original token identities.
Both quantify over **all finite words**, including the empty word.

* [Language.verify_sound](RustyLR/GrammarPath.lean) gives equality of
  the languages of the first and last grammars before resolving conflicts.
* [Marked.Preserved](RustyLR/Policy.lean) gives success and failure
  equivalence between an independently reconstructed reference parser
  and the decoded ordinary LR program **after** conflict resolution.
  The reference starts from the first grammar and its declarations.
  It includes [empty set lowering](#empty-terminal-sets) and mandatory
  expansion of cyclic optionals, then stops before marker selection.
  The same reference applies to `%optimize none` and optimized builds.

The distinction matters. Consider a priority that makes an alternative
with no finite completion win a conflict.

```rustylr
%tokentype char;
%start S;
%allow nonterm_unproductive(Never);
S: Empty 'x' | High 'x' Never | 'w';
Empty: ;
High: %dprec 1;
Never: 't' Never;
```

The grammar derives `x`. On lookahead `x`, `High` beats `Empty` and the
surviving branch cannot finish. The parser must reject `x` and accept
`w`. Pruning the second alternative would keep the unfiltered language
unchanged but would incorrectly restore the losing reduction.

### From grammar equations to LR paths

[Language.lean](RustyLR/Language.lean) defines the least solution of
the production equations and relates it to finite derivations. A terminal
class denotes its original members. [Interpretation.lean](RustyLR/Interpretation.lean)
checks inclusions in both directions, allowing an interpretation to inline
a symbol or to eliminate dead definitions. Each inclusion checks the
Cartesian coverage of terminal alternatives. [Rotation.lean](RustyLR/Rotation.lean)
handles the change in recursion direction for nonempty repetition.
The checked steps cover both value passes, the grammar changes, compaction,
optional expansion, marker selection and rotation. The proof keeps the
order of the declared start symbols. Language equality alone discards
multiplicity.

[Postorder.lean](RustyLR/Postorder.lean) identifies a derivation by its
shifts and numbered reductions. [Handles.lean](RustyLR/Handles.lean)
checks stack prefixes to recover such a derivation from each successful
run of the builder rows. For the converse, [Demands.lean](RustyLR/Demands.lean)
proposes FIRST sets, nullability and caller lookaheads.
[Completeness.lean](RustyLR/Completeness.lean) checks closure from every
entry point. Each required move must exist or be accounted for by a veto
from LR construction at that row and lookahead. A veto identifies the
losing shift or the exact losing production, including after renumbering
the LR cores.

[Recognition.Valid](RustyLR/Recognition.lean) relates these results to
the decoded table. A successful syntax path requires a derivation of the
original word. A rejected word of the grammar requires a veto on every
corresponding final derivation. If the builder resolves no conflicts,
every original word succeeds.

### Comparing resolved grammars

[Reference.lean](RustyLR/Reference.lean) rebuilds the original LR
contexts without consulting the optimized rows. The specification uses
`lowerEmptySets`, `LR.build`, `optionalCycle`, `expandOptional` and
`filterTakes`. With no empty set or optional cycle, `reference_direct`
gives the LR construction on the original productions. Otherwise it
applies the same mandatory transformations as the generator. A cyclic
intermediate table can offer different conflicts and fail to terminate.
The intended LR decisions are those
of the expanded grammar before inserting search preferences. For example,
the [recursive prefix tests](../rusty_lr/tests/integration/contracts.rs)
require both optimization modes to reject `!!t&t` at start `E`.

A size guard can refuse an expansion. `reference_sound` proves that a
successful reconstruction gives the same reference without the guard.
`reference_origin` ties its vetoes to the LR construction using those
exact productions. The reference and the ordered builder program both
undergo the stack, demand and termination checks. If neither construction
removes a move, the unfiltered language theorem suffices.

If either construction removes a move, [Marked.lean](RustyLR/Marked.lean)
specializes a nonterminal to its LR caller state. A missing shift removes
the corresponding alternative. A losing reduction adds a zero-width test
against the next original token or EOF. [Paint](RustyLR/Paint.lean) and
[Unpaint](RustyLR/Unpaint.lean) prove the two directions of
[Instance.realizes](RustyLR/Effective.lean). Erasing the tests in a
permitted derivation gives exactly a word accepted by that program.

[Pairing.lean](RustyLR/Pairing.lean) proposes common names for these
equations. It may inline linear definitions or merge equivalent callers.
[Quotient.lean](RustyLR/Quotient.lean) checks every equation in both
directions, including each original token and each lookahead test.
The proof relies on the checked equations, independently of the proposal
heuristic.

A test can be redundant. For example, a reduction may forbid `x`
while the following symbol can only start with `y`. If direct matching
fails, [Refinement.lean](RustyLR/Refinement.lean) splits a variable by
the token following its yield and the first token visible at its entry.
[Transitions.lean](RustyLR/Transitions.lean) reads a right side from
right to left. A token replaces the current lookahead. An allowed test
leaves it unchanged. [Intersection.lean](RustyLR/Intersection.lean)
checks both inclusions for all the resulting equations and roots,
including nullable returns and EOF. The verifier rejects incomplete
products and reports a separate error when the size budget is exceeded.
These methods are sufficient conditions. Failure to certify a translation
does not prove that it changes the language.

`Marked.same_acceptance` compares two decoded programs with the same
original snapshot and policy, even if they use different numbering,
layouts or optimizations. This result concerns whether **some** syntax
path succeeds. It does not equate parse trees, multiplicities or tied
choices across grammar rewrites. The [ordered path proof](README.md#ordered-syntax-paths)
starts at the ordered builder rows of one translation. It covers
multiplicity and early stopping there. The optional [uniqueness proof](Uniqueness.md)
adds a comparison across two builds. It proves that both eventually
enumerate the same number of syntactic successes, either zero or one.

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

`marker_choice` proves local preference inversion. `native_preference` shows
that explicit ordinary preferences take precedence over markers.
`priority_agreement` proves pairwise equality of the checked priorities.
`no_infinite_path` excludes infinite paths in either graph accepted by
the cycle detector. Constructing those graphs and comparing paired LR
actions are executable checks. `continuation_sound` proves that bypassing a forced row preserves the enabled continuations of
the destination. [Shortcuts.lean](RustyLR/Shortcuts.lean) proves payload
and extent properties for the unit and fold operations. The other checks
above are executable validations.
The [syntax theorem](#syntax-recognition) also checks the resulting LR
programs independently of these local conditions. Error recovery and
the timing of effects on unsuccessful branches require separate tests.

The emitter, snapshot boundaries, original grammar typing, Rust token
spelling and free-identifier analysis outside the [checked
fragment](#reads-in-reduce-actions) are trusted. For identity actions,
Lean checks that a required value exists. Rust aliases and coercions require
rustc. Source positions, diagnostic wording, allocator behavior, macro
expansion and range coalescing are outside this trace. The LR reconstruction
uses the supplied declarations and ordered productions as its starting point.
A trace alone cannot authenticate its source or prove that later code
generation consumed the recorded output.

From this directory, `lake build RustyLR.Grammar` checks the unit proofs and
the embedded mutation guards. These include an incomplete terminal family,
a duplicate, a competing reduction, a mistyped helper, reordered helpers
and a delay past a sibling.

[ChoiceTests.lean](ChoiceTests.lean) exercises the replay boundaries,
including missing trials, disconnected tables, reordered markers and
cycles before and after a rotation. Run `lake env lean ChoiceTests.lean`
from this directory after building the verifier.

[Development checks](README.md#development-checks) include mutations of
real normalization traces, row decisions, helper mappings and fold payloads.
