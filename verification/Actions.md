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

## Check all productions without an input

The optional `--check-action-contract` check takes a generator certificate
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
"$RUSTYLR_CHECKER" --check-action-contract "$out/choice.json" "$out/contract.json"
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
"$RUSTYLR_CHECKER" --check-value "$out/choice.json" "$out/input.json" "$out/case.json" "$out/path.json" "$out/result.json"
```

- `nonterminals` gives one sort per original nonterminal in order,
  including pattern helpers. Omit the final synthetic `Augmented`
  nonterminal and its virtual dispatch rules. The first `values` record
  contains the original snapshot at index zero. Read `ir.nts` there and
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
  rejection is allowed. The checker does not predict which branch wins.

[The expression checker](RustyLR/ActionTypes.lean) verifies the
[contract](RustyLR/ActionContract.lean). [The proof](RustyLR/ActionTotality.lean)
covers every original postorder with correctly sorted payloads. Each tree
returns a frame of the start sort or explicitly rejects if allowed. The
bound form checks actual payloads against original token identities and
uses exactly the contract's expressions. Once expansion and restoration
succeed, `judge_total` rules out evaluation errors and `select_total` rules
out silently dropping an answer when rejection is forbidden. Restoration,
valid spans and finding a path still have their own requirements. This
does not prove that a Rust callback implements the specification.

## Specify operations

Index `rules` by zero-based production IDs from the first typed snapshot.
The checker evaluates one expression per reached production, in original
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
