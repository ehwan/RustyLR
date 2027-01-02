# Checking a parse result

A **syntax path** is one accepting occurrence in a fixed decoded LR table,
after precedence and priority decisions. A path witness records only the
choices. The consumer supplies the generator certificate, start symbol and
input independently. The checker runs no Rust callbacks.

## Check one path

[Build the checker and CLI](README.md#verify-a-grammar), then run from the repository root.

```sh
out=target/certificates
mkdir -p "$out"
printf '%s\n' '%%' '%tokentype char;' '%start S;' "S: A | B; A: 'λ'; B: 'λ';" > "$out/choice.rustylr"
target/debug/rustylr --emit-certificate "$out/choice.json" "$out/choice.rustylr" "$out/choice.rs"
printf '%s\n' '{"start":0,"kind":"char","tokens":[955]}' > "$out/input.json"
printf '%s\n' '{"version":1,"start":0,"slots":[1]}' > "$out/path.json"
"$RUSTYLR_CHECKER" --check-path "$out/choice.json" "$out/input.json" "$out/path.json"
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
"$RUSTYLR_CHECKER" --enumerate-paths "$out/choice.json" "$out/input.json" > "$out/list.json"
"$RUSTYLR_CHECKER" --check-ambiguity "$out/choice.json" "$out/input.json" "$out/list.json"
"$RUSTYLR_CHECKER" --check-all "$out/choice.json" "$out/input.json" "$out/list.json"
```

| Mode before `CERT INPUT` | Last argument | Claim on this input |
|---|---|---|
| `--enumerate-paths` | Omit | Print the entire ordered syntax list as JSON |
| `--check-ambiguity` | List of two | Both addresses are valid and distinct, in either order |
| `--check-first` | One witness | The first syntactic success |
| `--check-prefix K` | List of K | Exactly the first K syntax paths in order |
| `--check-all` | List | All syntax paths, including duplicates of an erased trace |
| `--check-single` | One witness | Exactly one syntax path, at this address |

The [ordered checker](RustyLR/Enumeration.lean) expands the full cell in
DFS order and keeps pending siblings on its own work list. A prefix needs
no information about branches after its last answer. Following
[`DFS.requested`](RustyLR/DFS.lean), a zero-length prefix still requires a
first success. An exhaustive empty list proves that the decoded parser
has no syntax path on this input. A grammar can permit derivations vetoed
by policy. These are per-input claims, separate from
[grammar-wide uniqueness](Uniqueness.md).

The checker charges one step per visited configuration across the search,
including dead ends and accepting configurations. For two-path ambiguity
the step limit applies to each independent replay. Exhaustive enumeration
can require exponential time and output. A cutoff produces no certified list. The checker can refute a singleton after
two successes and a proposed exhaustive list after one excess success. A
successful exhaustive comparison still requires the entire search.

`Enumeration.erase` gives exactly the existing `DFS.paths` after dropping
the slots. `member` characterizes these addresses by `Path.Occurrence`
in both directions, and `addresses` proves no address is repeated.
`syntax_sound` and `two_sound` connect the CLI claims to the loaded table.
Two syntax paths need not produce different values. If a Rust action rejects
the first path, the first Rust success can fail `--check-first`.

## Check a production tree

For the example with two reductions on EOF, run

```sh
"$RUSTYLR_CHECKER" --emit-tree "$out/choice.json" "$out/input.json" "$out/path.json" > "$out/tree.json"
"$RUSTYLR_CHECKER" --check-tree "$out/choice.json" "$out/input.json" "$out/path.json" "$out/tree.json"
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

The [expansion checker](RustyLR/ParseTree.lean) replays that address on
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

## Check the original grammar tree

For a catalog that survives grammar optimizations, use

```sh
"$RUSTYLR_CHECKER" --emit-source-tree "$out/choice.json" "$out/input.json" "$out/path.json" > "$out/source.json"
"$RUSTYLR_CHECKER" --check-source-tree "$out/choice.json" "$out/input.json" "$out/path.json" "$out/source.json"
```

The encoding is the same as for `--emit-tree`. The production indices now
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

| Pass | How the checker restores that occurrence |
|---|---|
| Value passes and compaction | Keep the catalog index. Empty families add no entries. |
| Empty sets and pruning | Restore the original index and rank among equal productions. |
| Terminal quotient | Match the original children and projected production key, including duplicate rank. |
| Unit substitution | Insert each deleted production from the innermost child outwards. |
| Optional expansion | Read the variant number as take bits, restore absent and present nodes and remove synthetic markers. |
| Marker selection | Restore the exact earlier marker positions before undoing expansion. |
| Repetition rotation | Keep items and separators in input order, then close the right-recursive list. |

Each intermediate tree is [checked against its own catalog](RustyLR/PostorderCheck.lean).
The checker independently reconstructs the reference LR machine from the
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

## Check a value or a semantic prefix

Use [the action checker](Actions.md) with a specification selected by the
consumer. It checks expressions over original child values, spans,
constructors and explicit rejection. It can check the first K successful
values even when an earlier syntax path is rejected by that specification.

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

## Evidence and limits

The [checker](RustyLR/Path.lean) validates the complete version 4 generator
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
