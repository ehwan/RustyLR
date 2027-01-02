# Verifying a parse result

A **syntax path** is one accepting occurrence in a fixed decoded LR table,
after precedence and priority decisions. A path witness records only the
choices. The consumer supplies the generator certificate, start symbol and
input independently. The verifier runs no Rust callbacks.

## Verify one path

[Build the verifier and CLI](README.md#verify-a-grammar), then run from the repository root.

```sh
out=target/certificates
mkdir -p "$out"
printf '%s\n' '%%' '%tokentype char;' '%start S;' "S: A | B; A: 'λ'; B: 'λ';" > "$out/choice.rustylr"
target/debug/rustylr --emit-certificate "$out/choice.json" "$out/choice.rustylr" "$out/choice.rs"
printf '%s\n' '{"start":0,"kind":"char","tokens":[955]}' > "$out/input.json"
printf '%s\n' '{"version":1,"start":0,"slots":[1]}' > "$out/path.json"
target/debug/rustylr verify path "$out/choice.json" "$out/input.json" "$out/path.json"
```

Expect `Certified syntax path`. Slot 0 also succeeds. Slot 2, no slot,
or another slot after the first one fails. An unambiguous input can still
need a choice when a competing branch fails later.

Use zero-based declaration order for `start`. Omit the virtual start and
EOF from `tokens`. Choose the input kind for the grammar.

| Kind | Token representation |
|---|---|
| `char` | Unicode scalar values |
| `u8` | Integers from 0 to 255 |
| `patterns` | For a custom token type, the zero-based index of the first matching pattern, or the number of patterns for fallback |

For custom tokens the claim concerns the supplied pattern winners. It
does not establish that an actual Rust token has those matches. Use
[`--verify-certificate`](README.md#verify-a-grammar) to check the certificate
against the source and generated file. Select the exact build whose choices
you want to check. A witness can work on multiple inputs or builds when its
choices are legal on each. It does not authenticate a file or an execution.

## Order, ambiguity and exhaustion

Use the same certificate and independent input throughout. The consumer
chooses the claim and the length of the requested prefix. A list is a JSON
array of version 1 witnesses. In the example above, run

```sh
target/debug/rustylr verify enumerate-paths "$out/choice.json" "$out/input.json" > "$out/list.json"
target/debug/rustylr verify ambiguity "$out/choice.json" "$out/input.json" "$out/list.json"
target/debug/rustylr verify all "$out/choice.json" "$out/input.json" "$out/list.json"
```

| Mode between `rustylr verify` and `CERT INPUT` | Last argument | Claim on this input |
|---|---|---|
| `enumerate-paths` | Omit | Print the entire ordered syntax list as JSON |
| `ambiguity` | List of two | Both addresses are valid and distinct, in either order |
| `first` | One witness | The first syntactic success |
| `prefix K` | List of K | Exactly the first K syntax paths in order |
| `all` | List | All syntax paths, including duplicates of an erased trace |
| `single` | One witness | Exactly one syntax path, at this address |

The [ordered verifier](RustyLR/Enumeration.lean) expands the full cell in
DFS order and keeps pending siblings on its own work list. A prefix needs
no information about branches after its last answer. Following
[`DFS.requested`](RustyLR/DFS.lean), a zero-length prefix still requires a
first success. An exhaustive empty list proves that the decoded parser
has no syntax path on this input. A grammar can permit derivations vetoed
by policy. These are per-input claims, separate from
[grammar-wide uniqueness](Uniqueness.md).

The verifier charges one step per visited configuration across the search,
including dead ends and accepting configurations. For two-path ambiguity
the step limit applies to each independent replay. Exhaustive enumeration
can require exponential time and output. A cutoff produces no certified list. The verifier can refute a singleton after
two successes and a proposed exhaustive list after one excess success. A
successful exhaustive comparison still requires the entire search.

`Enumeration.erase` gives exactly the existing `DFS.paths` after dropping
the slots. `member` characterizes these addresses by `Path.Occurrence`
in both directions, and `addresses` proves no address is repeated.
`syntax_sound` and `two_sound` connect the CLI claims to the loaded table.
Two syntax paths need not produce different values. If a Rust action rejects
the first path, the first Rust success can fail `rustylr verify first`.

## Verify a production tree

For the example with two reductions on EOF, run

```sh
target/debug/rustylr verify emit-tree "$out/choice.json" "$out/input.json" "$out/path.json" > "$out/tree.json"
target/debug/rustylr verify tree "$out/choice.json" "$out/input.json" "$out/path.json" "$out/tree.json"
```

The second path yields

```json
{"version":1,"start":0,"terminals":[0],"postorder":[0,4,2]}
```

Read a zero as a shift of the next original terminal identity. A positive
integer reduces production `integer - 1` in the final grammar's catalog,
in nonterminal order and then declaration order within each nonterminal.
Here the parse shifts λ, reduces rule 3 to B and reduces rule 1 to S. The
virtual start and EOF are implicit. Supplying the other legal path's tree
fails. The expected witness remains a separate argument.

The [expansion verifier](RustyLR/ParseTree.lean) replays that address on
the decoded table and on the raw, bypassed and folded rows. It compares
the decoded and folded traces and checks the two
[`Trim` relations](RustyLR/Forks.lean) between adjacent logs. A skipped
reduction must be forced at that exact prefix. Each retained step has the
same complete menu on both sides. The limit applies separately to each
replay. Failure to align a path leaves the tree claim unproved.

`ParseTree.output_sound` ties the returned postorder to the selected
occurrence and to [`Recognition.TreeAt`](RustyLR/Recognition.lean),
including exclusion of a conflict-policy veto. This catalog is the grammar
**after grammar rewrites and before table shortcuts**. The tree retains
generated productions. The Rust value and source-level action code remain
outside this claim.

## Verify the original grammar tree

For a catalog that survives grammar optimizations, use

```sh
target/debug/rustylr verify emit-source-tree "$out/choice.json" "$out/input.json" "$out/path.json" > "$out/source.json"
target/debug/rustylr verify source-tree "$out/choice.json" "$out/input.json" "$out/path.json" "$out/source.json"
```

The encoding is the same as for `emit-tree`. The production indices now
refer to the **first typed grammar snapshot**, including generated helpers
and declarations later removed by the optimizer. Count every production
in catalog order, even those the chosen path never uses. The snapshot is
the one before empty-set lowering if that record exists, otherwise the
first input of the first `values` record or, without grammar optimization,
`normalization.source`. This is a grammar tree, not a Rust AST.

The [inverse passes](RustyLR/Unwind.lean) use the
[occurrence maps checked at generation](Grammar.md#production-occurrence-maps)
in reverse order on the chosen production postorder. The callback text and binding metadata remain
in the independently checked snapshots. The tree identifies where to read
them without executing them.

| Pass | How the verifier restores that occurrence |
|---|---|
| Value passes and compaction | Keep the catalog index. Empty families add no entries. |
| Empty sets and pruning | Restore the original index and rank among equal productions. |
| Terminal quotient | Match the original children and projected production key, including duplicate rank. |
| Unit substitution | Insert each deleted production from the innermost child outwards. |
| Optional expansion | Read the variant number as take bits, restore absent and present nodes and remove synthetic markers. |
| Marker selection | Restore the exact earlier marker positions before undoing expansion. |
| Repetition rotation | Keep items and separators in input order, then close the right-recursive list. |

Each intermediate tree is [checked against its own catalog](RustyLR/PostorderCheck.lean).
The verifier independently reconstructs the reference LR machine from the
original grammar and policy. It replays the restored log directly where
possible. Mandatory expansion may require a bounded search for a reference
log that restores to the same source tree. A successful candidate must
also replay. The step limit applies to each replay, restored postorder and
reference search separately. Restoration joins reversed fragments and
flattens the tree once per pass, including for deep right recursion.

[`SourceTree.output_sound`](RustyLR/SourceTree.lean) ties a successful result
to the specified optimized path, a derivation in the original grammar and
a permitted reference execution with the same restored postorder. This
is an individual check. It does not prove that every optimizer pass has a
total inverse or that every path across builds has a unique counterpart.

## Compare syntax paths for every input

Use `rustylr --require-path-equivalence` or
`Builder::new().require_path_equivalence(true)` to check an optimized
build against the same parsed input at optimization level `none`.
At level `none` the reference is the build itself. The verifier is
required. Both this option and `--require-unique` can be enabled together.
A missing proof fails generation before either output is replaced.

Run the following check on two version 4 certificates for the same original
grammar, policy and alphabet. There is no input file, witness or depth bound.

```sh
target/debug/rustylr verify path-equivalence base.json optimized.json
```

This is a sufficient test for **equal numbers of accepting syntax paths**
for every start and finite word, including rejected words and ambiguous
inputs. The two translations can use different layouts and terminal classes.
This check permits arbitrary multiplicity. [Uniqueness](Uniqueness.md)
separately proves an upper bound of one.

[The verifier](RustyLR/OrderedSearch.lean) builds a finite relation between
pairs of LR stack frames and their predecessors, then checks every row,
original token identity, virtual start and EOF. A single forced reduction
of a removed unary wrapper can advance one side alone. At every other
step all options must match in order. The reduction check uses the same
nonterminal name, stack effect and a common occurrence in the checked
catalog maps. The event label records the name, a representative local
ordinal and optional expansion masks. Terminal quotients can give several
original alternatives one label. Fresh markers have local labels.

[`Certified.allInputs`](RustyLR/OrderedComparison.lean) relates the complete
depth-first result lists, including repeated occurrences. The two raw
builder machines agree on successful choice addresses and projected
shift/reduction events in order. Each decoded iterator has the corresponding
results after its own shortcuts, for all windows and input chunkings.
[`Certified.sameChoices`](RustyLR/OrderedComparison.lean) concerns builder
addresses before shortcuts. Replay a Rust witness against its own table.
For exact original production trees on a specific word, use the next check.

A failed proof returns `Unknown` and exit code 1. The relation can be too
strong for repetition rotation, inlined choices, different points of
failure or unreachable pairs. Proposal search also stops at 100,000 edges.
None of these failures proves a difference. This command considers ordinary
syntax only. Recovery, merge scheduling, Rust rejection, returned values
and side effects are outside the claim.

## Compare all derivations across builds

Use two independently verified certificates for the same original grammar,
policy, alphabet and input. The verifier accepts two optimized builds as
well as a reference and an optimized build. For example, generate a
second layout of the first example and compare them.

```sh
target/debug/rustylr --optimize none --layout sparse --emit-certificate "$out/base.json" "$out/choice.rustylr" "$out/base.rs"
target/debug/rustylr verify compare-paths "$out/base.json" "$out/choice.json" "$out/input.json" > "$out/pairs.json"
target/debug/rustylr verify correspondence "$out/base.json" "$out/choice.json" "$out/input.json" "$out/pairs.json"
```

The version 1 report lists pairs in left-hand order. Each pair contains
`left` and `right` path witnesses and their common original `tree`.
The verifier independently exhausts both searches, restores each original
production tree, proposes a stable matching and verifies both projections.
This keeps duplicate occurrences, even when the restored tree is identical.

By default the two orders must coincide. Pass `--ties` immediately after
either command to permit a restricted form of [reordering](../SYNTAX.md#how-ties-are-explored).
Every crossed pair must diverge first at two distinct reductions in **both**
decoded traces. The two executions on each side have the same prefix up to
that point. A shift/reduce reversal fails even if the shift had only the
default preference. Equality of counts alone never suffices.

[`Correspondence.verify_sound`](RustyLR/Correspondence.lean) proves complete
coverage, equal original trees and a permutation of the right-hand results.
`Ordered.strict` gives exact order without ties. This is per input, separate
from [static uniqueness](Uniqueness.md). Search and output can be exponential.
A hash table groups equal postorders in stable order. Checking all crossed
positions can take quadratic time in the number of answers. The `--steps`
limit applies separately to each enumeration, replay and reference search.
If direct restoration fails, repeating the reference search for each result
can also take quadratic time. A cutoff or failed proposal leaves equivalence
unproved.

## Verify a value or a semantic prefix

Use [the action verifier](Actions.md) with a specification selected by the
consumer. It checks expressions over original child values, spans,
constructors and explicit rejection. It can check the first K successful
values even when an earlier syntax path is rejected by that specification.
For a grammar with `%merge`, use the [merge graph](Actions.md#verify-a-merge-graph)
to include the contributions of other paths before checking a parent.

## Recording in Rust

Enable [runtime recording](../RUNTIME.md#recording-syntax-witnesses) to produce
the witness file directly. Only the chosen slots are stored. A checkpoint
saves the length before the fork. Resumption discards the abandoned suffix
and searches strictly after the slot previously tried, even for equal rule
IDs. Look up the original row when committing the move, since prediction
may already have removed some or all of its siblings. Queries add no choices.

The recorder shares a single vector between nested live prefixes. Producing
an answer copies the vector while more work is pending and moves it on the
last branch. A failure to allocate a copy is a search failure. Never treat
an iterator error or a caller's early stop as evidence of exhaustion.

## Recovery witnesses

A recovery decision depends on every stack at the current token. Use a
separate report for a complete input. Supply the locations independently,
one half-open span per token in order, allowing gaps and zero width. Give
the EOF position after the last span. Using `out` from the first example,
run this on `ax?b`.

```sh
printf '%s\n' '%%' '%tokentype char;' '%start S;' "S: 'a' error 'b' | 'a' 'x' 'y' 'z';" > "$out/repair.rustylr"
target/debug/rustylr --emit-certificate "$out/repair.json" "$out/repair.rustylr" "$out/repair.rs"
printf '%s\n' '{"start":0,"kind":"char","tokens":[97,120,63,98]}' > "$out/word.json"
printf '%s\n' '{"spans":[{"start":1,"stop":2},{"start":5,"stop":6},{"start":9,"stop":10},{"start":13,"stop":14}],"eof":14}' > "$out/locations.json"
target/debug/rustylr verify emit-recovery "$out/repair.json" "$out/word.json" "$out/locations.json" > "$out/recovery.json"
target/debug/rustylr verify recovery "$out/repair.json" "$out/word.json" "$out/locations.json" "$out/recovery.json"
```

Expect `Certified syntax recovery paths`. The path pops the shifted `x`,
shifts a synthetic error and discards `?`. Its occupied extent is `5..10`.
An insertion alone has an unoccupied extent even when a real token of
the same width would be occupied.

The version 1 report lists successful paths in order, including duplicates.
Each path has an event per input position, including virtual start and EOF.
`choice` is the zero-based ordinal among successful shift routes on that
lookahead, with their preceding production IDs in `reductions`. A `repair`
records the pop count, the corresponding route on synthetic error and the
error extent. The ordinal addresses the routes at the nearest cut, even
when several routes share a destination. A null outer choice means discard
after a failed retry. The reported extent covers the popped symbols and
any token discarded at that position. The stack separately retains the
whole list extent when a shift folds an append.
An empty list of paths means no syntax success after recovery.

[The frontier](RustyLR/RecoveryFrontier.lean) probes each parent once
before deciding whether to recover. [`Frontier.project`](RustyLR/RecoveryProjection.lean)
proves agreement with [panic recovery](README.md#panic-recovery), so the
verifier does not replay the full frontier a second time.
[`Certified.ordered` and `Certified.events`](RustyLR/RecoveryEvents.lean)
relate the serialized histories to ordered groups of ordinary shifts,
repairs and retries, including duplicate routes and empty groups. They
identify the selected rule lists, pop counts, computed extents and index
of each route. A deeper pop requires completed negative probes. A folded
append of an occupied token has the same range as a shift and reduction
in this extent model. This does not identify arbitrary Rust location
implementations.
All reductions succeed in this profile. Action rejection and semantic merges
require separate evidence. A `--steps N` limit here bounds the depth of
each single-lookahead probe. Total work and report size can be exponential.
Run `python3 -B verification/recovery_paths.py target/debug/rustylr` to
compare the ranges with a generated Rust parser.

## Counted repetitions

For the [counted driver](Encoding.md#counted-repetitions), a deterministic
path can have no slots even though a compact loop replaces a large private
LR region. Request its expansion explicitly. For a field of two or more
digits followed by a semicolon, check the input `34;` with

```sh
out=target/certificates
mkdir -p "$out"
cat > "$out/field.rustylr" <<'GRAMMAR'
%%
%tokentype u8;
%start S;
S(Vec<u8, $allocator>): xs=[b'0'-b'9']{2,128} b';'! { xs };
GRAMMAR
target/debug/rustylr --emit-certificate "$out/field.json" "$out/field.rustylr" "$out/field.rs"
printf '%s\n' '{"start":0,"kind":"u8","tokens":[51,52,59]}' > "$out/field-input.json"
printf '%s\n' '{"version":1,"start":0,"slots":[]}' > "$out/field-path.json"
target/debug/rustylr verify emit-counted "$out/field.json" "$out/field-input.json" "$out/field-path.json" > "$out/run.json"
target/debug/rustylr verify counted "$out/field.json" "$out/field-input.json" "$out/field-path.json" "$out/run.json"
```

Expect `Certified counted execution`. Every segment has its compact
action word, row, lookahead class and expanded decoded moves. These
include the virtual start and EOF. Zero denotes a shift, and a positive
number denotes one plus a decoded production index.

Each positive run has a `visit` with the field index, half-open token
interval, projected row after each shift, pending lookahead and retained
input indices. The example retains `[0,1]`. Discarded runs use null.
An optional empty run keeps its ordinary reductions and has no visit.

[CountedPaths](RustyLR/CountedPaths.lean) checks the ordinary path,
entry, caller stack and pending class on return, exterior actions and
gotos, and the final accepting row. The [generation proof](Encoding.md#counted-repetitions)
already covers every loop count and class. `handoff_sound` uses it to
derive each projected row and the same return for the ordinary region and
counter at any inline capacity. This avoids replaying that region a second
time. `Execution.expansion` proves that the segments concatenate to the
requested moves, so the verifier need not rebuild the full trace for a
second comparison. `output_sound` connects the moves to the requested
path and the original language. A non-counted certificate, blocked path,
truncated run or exhausted path budget fails this request. Selection of a
particular Rust driver at runtime and outer action values remain outside
the claim. Run `python3 -B verification/counted_paths.py target/debug/rustylr`
to exercise the generated driver with split input.

## Evidence and limits

The [verifier](RustyLR/Path.lean) validates the complete version 4 generator
certificate and keeps its decoded machine. At each competing cell, consume
one zero-based index into [DFS order](RustyLR/DFS.lean), including a shift
in its preferred position. Count every slot before preview pruning, even
when two slots have identical moves. Recompute all forced actions.
The path must consume exactly the framed word and all choices.

`Path.check_sound` proves that a successful check yields the specified
occurrence and membership of the original token identities in the grammar.
`Occurrence.replay` proves the converse for a legal occurrence with enough
steps. This is a syntax claim. It does not establish a particular source
tree, a Rust return value, recovery, merge semantics, or a result's rank.

The default limit is 1,000,000 steps including the final acceptance check.
Append `--steps N` to change it. Only exit status 0 certifies the claim.
Exit 1 reports a failed check, including exhaustion of the step limit.
A limit or invalid path gives no evidence of rejection of the input.
Exit 2 indicates incorrect usage.

Run `python3 -B verification/paths.py target/debug/rustylr` for the
[kernel examples](PathTests.lean) and replay tests on generated certificates.
