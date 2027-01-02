# Verifying semantic results

The consumer supplies a total expression language over [original production
occurrences](Paths.md#verify-the-original-grammar-tree). The generator,
the Rust callback and the supplied result cannot choose the specification.
Rust actions may do I/O, use mutable aliases, panic or diverge. A successful
check proves the supplied canonical value satisfies the specification for
the chosen path. It makes no claim about which Rust instructions ran,
whether they terminate, or how a Rust object was converted to this value.

## Try a rejection and a value

Run the [two-choice example](Paths.md#verify-one-path) first. The grammar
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
target/debug/rustylr verify rejection "$out/choice.json" "$out/input.json" "$out/spec.json" "$out/a.json"
target/debug/rustylr verify value "$out/choice.json" "$out/input.json" "$out/spec.json" "$out/path.json" "$out/result.json"
target/debug/rustylr verify emit-values "$out/choice.json" "$out/input.json" "$out/spec.json" > "$out/values.json"
target/debug/rustylr verify values --single "$out/choice.json" "$out/input.json" "$out/spec.json" "$out/values.json"
```

A single result has a value, a half-open span and an occupancy bit. An
ordered list contains one `{"path": WITNESS, "result": RESULT}` object
per success. Keep duplicates. To check values produced by Rust, construct
this list independently, using the witness returned with each ordinary
value. [The integration test](paths.py) runs a generated Rust parser and
compares its integers and addresses to [separate specifications](actions.py).

## Verify all productions without an input

Use [the calculator grammar](../example/calculator/src/parser.rustylr)
and its [complete contract](examples/calculator.actions.json) to check
the action specification before writing any Rust. From the repository
root, run

```sh
target/debug/rustylr --require-action-contract verification/examples/calculator.actions.json \
  --require-unique --require-path-equivalence \
  example/calculator/src/parser.rustylr target/calculator.rs
```

The verifier must be available. The two path options are independent of
the contract. Omit `--require-unique` for ambiguous grammars. The calculator
specification models mathematical integers. It does not model overflow
during Rust `i32` evaluation. A Cargo build script can use the same policy.

```rust
println!("cargo::rerun-if-changed=src/parser.rustylr");
println!("cargo::rerun-if-changed=src/actions.json");
rusty_lr::build::Builder::new()
    .file("src/parser.rustylr")
    .require_action_contract("src/actions.json")
    .build(&output);
```

The v4 certificate does not store this contract. Keep it as a separate
input. To repeat the action check when checking the
generated Rust, pass the same option with `--verify-certificate`. For an
already exported certificate, `rustylr verify action-contract` takes a generator certificate
and a complete specification. No parser input, spans, payloads, DFS budget
or path witness are required. For the same two-choice grammar, run

```sh
cat > "$out/contract.json" <<'JSON'
{
  "version": 1,
  "terminals": [],
  "nonterminals": ["integer", "integer", "integer"],
  "allowReject": true,
  "rules": [
    {"id": 0, "expr": {"child":{"index":0}}},
    {"id": 1, "expr": {"child":{"index":0}}},
    {"id": 2, "expr": "reject"},
    {"id": 3, "expr": {"lit":{"n":7}}}
  ]
}
JSON
target/debug/rustylr verify action-contract "$out/choice.json" "$out/contract.json"
```

Expect `Certified action contract`. The same contract can supply all
actions for a value check. Include it as the `contract` member of the
input-specific specification. This form has no separate `rules` field.

```sh
python3 - "$out" <<'PY'
import json, pathlib, sys
root = pathlib.Path(sys.argv[1])
case = dict(contract=json.loads((root / "contract.json").read_text()),
            spans=[dict(start=0, stop=2)], eof=2, payloads=[])
(root / "case.json").write_text(json.dumps(case))
PY
target/debug/rustylr verify value "$out/choice.json" "$out/input.json" "$out/case.json" "$out/path.json" "$out/result.json"
```

- `nonterminals` gives one sort per original nonterminal in order,
  including pattern helpers. Omit the final synthetic `Augmented`
  nonterminal and its virtual dispatch rules. The first `values` record
  normally contains the original snapshot at index zero. If an `emptySets`
  record precedes it, use that earlier snapshot instead. Read `ir.nts` and
  enumerate each entry's `rules` in order to obtain production IDs.
  Duplicate productions need separate entries, including alternatives
  eliminated later.
- Use `integer`, `unit`, `node` or `any`. The `node` sort allows any
  tag and children. Only a known integer can be used for arithmetic.
  For literal inputs leave `terminals` empty. For custom inputs supply
  one sort per declared pattern and one for the fallback. For example,
  use `["integer","unit","any"]` for a number, a plus sign and the
  fallback. A class containing different sorts has sort `any`.
- Both branches of a conditional are checked. `allowReject: false`
  forbids even a syntactically unreachable `reject`. With `true`, a
  rejection is allowed. The verifier does not predict which branch wins.

[The expression verifier](RustyLR/ActionTypes.lean) verifies the
[contract](RustyLR/ActionContract.lean). [The proof](RustyLR/ActionTotality.lean)
covers every original postorder with correctly sorted payloads. Each tree
returns a frame of the start sort or explicitly rejects if allowed. The
bound form checks actual payloads against original token identities and
uses exactly the contract's expressions. Once expansion and restoration
succeed, `judge_total` rules out evaluation errors and `select_total` rules
out silently dropping an answer when rejection is forbidden. Restoration,
valid spans and finding a path still have their own requirements. This
does not prove that a Rust callback implements the specification.

### Verify merge operators during generation

For a grammar with `%merge`, wrap the action contract under `"actions"`
and include the same `"merges"` array used by the [merge policy](#verify-a-merge-graph).
A plain action contract cannot certify a merge grammar. For the sum example
below the action sorts are `"integer"`, and the addition operator consumes
two integers and must produce an integer. Replacing it with `"unit"` fails
even before a particular input has two competitors.

Use the wrapped contract with `action-contract`. Supply that same
object in a `contract` member with `spans`, `eof` and `payloads` for
`emit-merges` or `merges`. [MergeContract](RustyLR/MergeContract.lean)
checks that each marked nonterminal has exactly one operator. For a
nonterminal of sort K, it must accept two K operands, return K and never
reject. `fold_total` proves this for every intermediate accumulator given
well-sorted contributions. The choice of live contributions, their order
and agreement with a particular graph are still checked per input.

## Specify operations

Index `rules` by zero-based production IDs from the first typed snapshot.
The verifier evaluates one expression per reached production, in original
postorder. Child indices count every original right-hand-side symbol from
the left, starting at zero, even if a value or location was optimized away.
An unknown or duplicate rule, a bad child index, a missing action on a
visited reduction, or arithmetic on a non-integer is an error. A reduction
that explicitly rejects its branch needs no action for a later parent.

Evaluation proceeds left to right and stops at the first rejection or error.
Arithmetic checks each operand before evaluating the next. For example,
subtracting `"unit"` from `"reject"` rejects the path. Swapping those operands
makes the first type check fail, which aborts the request.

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

For `values` select `--prefix K`, `--all` or `--single`. The
[syntax search](Paths.md#order-ambiguity-and-exhaustion) still visits the
earlier paths. The verifier restores each needed source tree and applies the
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
judgments to the restored production tree. Its ordered verifier keeps errors
in the stream until the requested prefix has been checked. It never treats
a producer's rejection flag as a proof.

## Verify a merge graph

An ordinary path supplies only one participant. For [`%merge`](../SYNTAX.md#merge)
ask the verifier to build or verify a graph from **all** syntax occurrences.
The independent policy contains an `actions` specification as above and a
`merges` list keyed by zero-based nonterminal index in the original typed
grammar. Give exactly one operator for each marked nonterminal, including
`"unit"` for an untyped merge. The two children are the accumulator and the
next participant. Operators cannot contain `"reject"`.

For example, count the two groupings of `n+n+n`. Run from the repository
root with [the verifier and CLI](README.md#verify-a-grammar) built.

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
target/debug/rustylr verify emit-merges "$out/sum.json" "$out/sum-input.json" "$out/sum-policy.json" > "$out/graph.json"
target/debug/rustylr verify merges "$out/sum.json" "$out/sum-input.json" "$out/sum-policy.json" "$out/graph.json"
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
folds. It requires strictly increasing, in-range sample IDs at each node.
Every source walk must find its samples, and every stored sample in
every node must occur in a walk. A node cannot be empty or duplicate a
key. `Merging.Selection` specifies which attempts failed, which paths
stayed live and which path first contributed a shape. The verifier
indexes keys, samples, roots and live memberships. `Merging.cache_eq`
relates the row index to ordinary list lookup.
This is a specified source-level order. Rust permits [other fold
orders](../SYNTAX.md#when-merging-happens). No Rust execution or physical
stack sharing is attested. The verifier refuses cyclic dependencies and
distinct addresses restored to identical entire source postorders. It
does not combine this profile with panic recovery.

The `--steps` limit applies separately to syntax enumeration and each
restoration or replay. It does not bound graph construction, scheduling,
expression evaluation or report size. The path count can be exponential.
Packing retains one sample per visited node and path. Scheduling can
still rescan unresolved nodes and their dependencies.

After [building the verifier](README.md#build-and-replay), run
`python3 -B verification/merges.py target/debug/rustylr` for comparisons
with generated parsers and mutations of the graph, participants and values.
