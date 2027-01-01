# Checking semantic results

The consumer supplies a total expression language over [original production
occurrences](Paths.md#check-the-original-grammar-tree). The generator,
the Rust callback and the supplied result cannot choose the specification.
Rust actions may do I/O, use mutable aliases, panic or diverge. A successful
check proves the supplied canonical value satisfies the specification for
the chosen path. It makes no claim about which Rust instructions ran,
whether they terminate, or how a Rust object was converted to this value.

## Try a rejection and a value

Run the [two-choice example](Paths.md#check-one-path) first. The grammar
has two paths for λ. For this example choose an independent semantics that
rejects A, gives B the integer 7, and passes B's value through S. The
example grammar has no Rust action that computes 7.

```sh
cat > "$out/spec.json" <<'JSON'
{
  "version": 1,
  "rules": [
    {"id": 1, "expr": {"child":{"index":0}}},
    {"id": 2, "expr": "reject"},
    {"id": 3, "expr": {"lit":{"n":7}}}
  ],
  "spans": [{"start":0,"stop":2}],
  "eof": 2,
  "payloads": []
}
JSON
printf '%s\n' '{"version":1,"start":0,"slots":[0]}' > "$out/a.json"
printf '%s\n' '{"value":{"integer":{"n":7}},"span":{"start":0,"stop":2},"occupied":true}' > "$out/result.json"
"$RUSTYLR_CHECKER" --check-rejection "$out/choice.json" "$out/input.json" "$out/spec.json" "$out/a.json"
"$RUSTYLR_CHECKER" --check-value "$out/choice.json" "$out/input.json" "$out/spec.json" "$out/path.json" "$out/result.json"
"$RUSTYLR_CHECKER" --emit-values "$out/choice.json" "$out/input.json" "$out/spec.json" > "$out/values.json"
"$RUSTYLR_CHECKER" --check-values --single "$out/choice.json" "$out/input.json" "$out/spec.json" "$out/values.json"
```

A single result has a value, a half-open span and an occupancy bit. An
ordered list contains one `{"path": WITNESS, "result": RESULT}` object
per success. Keep duplicates. To check values produced by Rust, construct
this list independently, using the witness returned with each ordinary
value. [The integration test](paths.py) runs a generated Rust parser and
compares its integers and addresses to [separate specifications](actions.py).

## Specify operations

Index `rules` by zero-based production IDs from the first typed snapshot.
The checker evaluates one expression per reached production, in original
postorder. Child indices count every original right-hand-side symbol from
the left, starting at zero, even if a value or location was optimized away.
An unknown or duplicate rule, a bad child index, a missing action on a
visited reduction, or arithmetic on a non-integer is an error. A reduction
that explicitly rejects its branch needs no action for a later parent.

| JSON expression | Result |
|---|---|
| `"unit"` | Unit |
| `{"lit":{"n":-3}}` | Mathematical integer, without Rust overflow or wrapping |
| `{"child":{"index":0}}` | First child value |
| `"start"`, `"stop"`, `"eof"` | Span endpoints of the current reduction or the consumer's EOF position |
| `{"childStart":{"index":0}}`, `{"childStop":{"index":0}}` | Child span endpoints |
| `{"node":{"tag":"Pair","left":L,"right":R}}` | Binary constructor applied to two expressions |
| `{"sub":{"left":L,"right":R}}` | L minus R, with the same format for `add` and `mul` |
| `{"ifEq":{"left":L,"right":R,"yes":Y,"no":N}}` | Compare values structurally and evaluate only the selected branch |
| `"reject"` | Reject this occurrence |

A canonical value is `"unit"`, `{"integer":{"n":-3}}`, or a `node` with
two canonical values. Expressions can use `lit` to produce integers.
Use a unit child for a unary node. The language has no loops, external
calls or mutable state.

## Input, spans and policy

For `char` and `u8` the shift value is the supplied integer scalar or
byte and `payloads` must be empty. For custom tokens supply one canonical
payload per pattern winner. The consumer is responsible for the tokenizer,
pattern outcomes and payloads. Every input token requires a span. Use
nondecreasing, nonoverlapping spans, possibly with gaps or zero width.
`eof` must be at or after the last token's end.

A shifted token is occupied, even when its endpoints coincide. Empty
subtrees have no extent. They receive the previous token's end, or zero
before the first token. A parent covers its first through last occupied
children. These are explicit range semantics. A custom Rust location type
must agree with this model to compare its output.

For `--check-values` select `--prefix K`, `--all` or `--single`. The
[syntax search](Paths.md#order-ambiguity-and-exhaustion) still visits the
earlier paths. The checker restores each needed source tree and applies the
consumer's expressions. Only a checked rejection removes a path. Missing
evidence or exhausted budgets fail the request, including for a zero-length
prefix that still needs a first success. Later branches are unnecessary for
a completed prefix. An exhaustive empty list proves absence of successes
under this specification. A single checked value says nothing about rank.

The optional final `--steps N` bounds the syntax search and each nested
replay or source restoration separately. It does not bound the cost of
integer arithmetic, expression evaluation, JSON decoding or the whole
process. Restrict resources separately for untrusted inputs.

[ActionSpec](RustyLR/ActionSpec.lean) proves that a value consumes every
step and that rejection follows a successful prefix ending at a rejecting
reduction. [ActionResults](RustyLR/ActionResults.lean) connects these
judgments to the restored production tree. Its ordered checker keeps errors
in the stream until the requested prefix has been checked. It never treats
a producer's rejection flag as a proof.

## Check a merge graph

An ordinary path supplies only one participant. For [`%merge`](../SYNTAX.md#merge)
ask the checker to build or verify a graph from **all** syntax occurrences.
The independent policy contains an `actions` specification as above and a
`merges` list keyed by zero-based nonterminal index in the original typed
grammar. Give exactly one operator for each marked nonterminal, including
`"unit"` for an untyped merge. The two children are the accumulator and the
next participant. Operators cannot contain `"reject"`.

For example, count the two groupings of `n+n+n`. Run from the repository
root with [the checker and CLI](README.md#verify-a-grammar) built.

```sh
out=target/certificates
mkdir -p "$out"
cat > "$out/sum.rustylr" <<'GRAMMAR'
%%
%tokentype char;
%start S;
%merge S { lhs + rhs };
S(i32): l=S '+' r=S { l * r } | 'n' {{ 1 }};
GRAMMAR
target/debug/rustylr --emit-certificate "$out/sum.json" "$out/sum.rustylr" "$out/sum.rs"
printf '%s\n' '{"start":0,"kind":"char","tokens":[110,43,110,43,110]}' > "$out/sum-input.json"
cat > "$out/sum-policy.json" <<'JSON'
{
  "actions": {
    "version": 1,
    "rules": [
      {"id":0,"expr":{"mul":{"left":{"child":{"index":0}},"right":{"child":{"index":2}}}}},
      {"id":1,"expr":{"lit":{"n":1}}}
    ],
    "spans": [{"start":0,"stop":1},{"start":1,"stop":2},{"start":2,"stop":3},
              {"start":3,"stop":4},{"start":4,"stop":5}],
    "eof": 5,
    "payloads": []
  },
  "merges": [{"id":0,"expr":{"add":{"left":{"child":{"index":0}},"right":{"child":{"index":1}}}}}]
}
JSON
"$RUSTYLR_CHECKER" --emit-merges "$out/sum.json" "$out/sum-input.json" "$out/sum-policy.json" > "$out/graph.json"
"$RUSTYLR_CHECKER" --check-merges "$out/sum.json" "$out/sum-input.json" "$out/sum-policy.json" "$out/graph.json"
```

Expect `Certified specified merge graph` and one integer result of 2.
The version 1 report contains the ordered syntax paths, a graph with one
root reference per path, its evaluation rows and the surviving results.
All references use zero-based indices.

1. [Pack](RustyLR/MergeGraph.lean) the restored production trees. Key each
   merge by the residual stack of graph node IDs, the nonterminal and the
   half-open token interval. Equal byte positions alone do not identify a
   token interval. Outside a merge, retain the production ID and ordered
   child IDs too. Replay every source postorder on the completed graph.
2. [Evaluate](RustyLR/MergeResults.lean) a node only when the prefix and
   all children have finished. A rejected prefix, child or candidate
   removes that occurrence. Keep every live path ID, but only the first
   live occurrence of each production and child tuple contributes. This
   counts equal values from different alternatives separately and counts
   a subtree with several continuations once.
3. Fold the successful candidates in first-live DFS order. Keep the
   first location. The accumulator list includes the initial candidate,
   so `n` participants require `n-1` joins for positive `n`. A parent sees
   only the final value. Report each successful root at its first live
   path. Rejecting a parent cannot restore the individual operands.

`Merging.output_sound` relates the checked graph to exhaustive path
enumeration, the per-path walks and the dependency schedule of binary
folds. This is a specified source-level order. Rust permits [other fold
orders](../SYNTAX.md#when-merging-happens). No Rust execution or physical
stack sharing is attested. The checker refuses cyclic dependencies and
distinct addresses restored to identical entire source postorders. It
does not combine this profile with panic recovery. The search can be
exponential before any packing, with additional graph processing and
memory costs. Use the same `--steps` limits as for semantic enumeration.

Run `python3 -B verification/merges.py target/debug/rustylr` for comparisons
with generated parsers and mutations of the graph, participants and values.
