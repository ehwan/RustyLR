# Grammar differential tests

Build the [Lean verifier](../../verification/README.md) before running this harness. It validates every generated parser. The fixed grammar families also have a deliberately stricter differential comparison of tie order and diagnostic details. A difference there requires investigation against the [result](../../RUNTIME.md#result-order) and [failure](../../SYNTAX.md#reporting-failures) contracts.

The [bootstrap script](../bootstrap_test.sh) and [nightly workflow](../../.github/workflows/grammar-diff-nightly.yml) use the same [batch runner](run_seeds.py).

| Trigger | Seeds | Local command from the repository root |
| --- | --- | --- |
| Local bootstrap or push to `main` | 42 and 17 | `python3 scripts/grammar-diff/run_seeds.py fixed` |
| Pull request to `main` | 42 and 17 plus 2 random seeds | `python3 scripts/grammar-diff/run_seeds.py pr` |
| Daily at 00:00 UTC (09:00 KST) or manual workflow run | 32 random seeds | `python3 scripts/grammar-diff/run_seeds.py nightly` |

Random seeds are unsigned 64-bit integers. Each batch excludes both fixed seeds from the random sample and avoids duplicates. Rerunning a job draws a fresh sample.

Run a single seed from the repository root with

```sh
cargo run --manifest-path scripts/grammar-diff/Cargo.toml
```

The default seed is 42. Set `GRAMMAR_SEED` to any unsigned 64-bit decimal integer to generate another grammar. Cargo rebuilds the parsers when the seed changes. The separate workspace keeps these generated parsers out of ordinary package builds.

Each seed builds a finite grammar over `a` and `β`. Four levels combine earlier nonterminals with terminals, other nonterminals and empty alternatives. Each level adds at most one character, so the test can enumerate every candidate word of length zero through five. For each word it also tries

- an `x` prefix with two competing parses and a rejecting action
- a `y` prefix where only the rejecting alternative is available
- parentheses with and without an injected error or closing delimiter
- a trailing unexpected token

The [build script](build.rs) requires [generator verification](../../CONTRIBUTING.md#verify-lr-table-transformations) for every seed, layout and optimization level. A failed check stops generation before the runtime comparisons below.

The test uses `none` with sparse tables as its reference. It checks all four optimization levels with both explicit table layouts. It compares the first parse against the first item of the full enumeration, then checks every result in order, including duplicates. Each production synthesizes the word and a postorder trace of production IDs and byte spans. Recovery records the span of `error`. Failures retain the offending token, logical index, byte span, expected terminals and action errors with their own traces.

On generated grammars each parser also compares the ordered successes of single-token feeds with batch enumeration. For ordinary successes it repeats the parse with gaps between token spans. The expected spans move each token start past its gap and leave empty productions at the preceding end. This catches a leading empty child extending its parent, which contiguous input alone cannot reveal.

## What the oracle checks

The [oracle](src/oracle.rs) expands the finite grammar from `N0` through `N4` without consulting LR tables or running generated parsers. It then applies the surviving `Root` alternatives. For each of the 63 words, including the empty string, the oracle checks all seven inputs.

- Each ordinary parse returns the original word. The trace lists the children from left to right before the parent. Spans count UTF-8 bytes. At seed 42 the empty `N2` between the two characters of `ββ` spans `2..2`. The oracle compares complete traces with multiplicity. For `x` all `Left` results must precede all `Right` results.
- The next characters of all possible continuations give the expected terminals after each successful feed. The check expands terminal classes to concrete characters, including a fallback representative (`!`). It uses `$` for EOF and `#` for the recovery symbol. On syntax failure it checks the first impossible token or EOF, logical index, byte span and expected terminals excluding `#`.
- After `y`, a viable first token of `N4` (or EOF for a nullable `N4`) triggers `Reject`. The only failed branch must report `"rejected"`, the action at `0..1` and no expected terminals. Other lookaheads fail syntactically. The same rule applies to `x` if reduction removes both successful branches.
- A valid parenthesized word includes the enclosing action. On an unexpected token inside parentheses, recovery discards the content up to the closing delimiter. Every recovered result must return an empty string and end with the `error` action spanning the discarded bytes. Missing delimiters fail at EOF.

The eight parsers still compare exact enumeration order, syntax failure histories and recovery paths. The oracle does not predict search order within a branch, the full histories of failed or unwound stacks, or the number of recovery candidates. This template has no `%merge` actions.

## Overlapping token patterns

Run `cargo test --manifest-path scripts/grammar-diff/Cargo.toml --test token_order` to compare a [fixed enum grammar](tests/token_order.rustylr) across the same eight configurations. The [reference match](tests/token_order.rs) follows [declaration order](../../SYNTAX.md#token-definition-must-defined). The test checks values, actions, rejection positions, wildcards and negated sets. Bootstrap runs it once, independently of the random seeds.

## Reproducing a failure

The runner prints each seed before starting Cargo, so a build failure also identifies its seed. It continues through the batch, then exits unsuccessfully if any comparison failed. The final log lists the tested GitHub commit and one command per failed seed. Check out that revision and run the printed command, for example

```sh
GRAMMAR_SEED=17 cargo run --manifest-path scripts/grammar-diff/Cargo.toml
```

The grammar and all eight generated modules are written to the build script's `OUT_DIR`. Use `cargo run -vv` to locate it. A signature starting with `oracle/` means all eight observations agreed and differed from the independent expectation.

## Reducing a mismatch

Use `oracle` for a shared failure. For example, if all eight parsers report the same wrong span on `xβaaaa` at seed 42, run

```sh
python3 scripts/grammar-diff/minimize.py reduce 42 oracle 'xβaaaa' /tmp/oracle-case
python3 scripts/grammar-diff/minimize.py replay /tmp/oracle-case
```

Each candidate in oracle mode must still produce identical observations across all eight parsers. The oracle accepts ordered subsets of the seed's productions with their original actions. It recomputes the language, traces and expectations after each deletion. Changing an action, using an unrelated grammar or introducing a disagreement between parsers invalidates the candidate. A regular batch run with `GRAMMAR_DIFF_FILE` set still compares only the eight parsers, so it can use a hand-edited grammar.

When the comparison reports a difference between `none_sparse` and another configuration, pass the seed, the other configuration, the input and a new directory to [minimize.py](minimize.py). For example, if `speed_dense` disagrees on `xβaaaa` at seed 42, run

```sh
python3 scripts/grammar-diff/minimize.py reduce 42 speed_dense 'xβaaaa' /tmp/grammar-case
python3 scripts/grammar-diff/minimize.py replay /tmp/grammar-case
```

Use `''` for empty input. The first command exits without creating the directory if the original observations agree. Otherwise it tries deleting contiguous runs of characters and individual productions, pruning unreachable nonterminals. Each grammar change requires a rebuild. The search stops when neither kind of deletion preserves the mismatch. This gives a local minimum for the seeded template. It leaves Rust actions intact.

Both modes preserve the outcomes (success, recovery, action rejection or syntax error) and the kind of difference. The oracle tracks duplicate derivations by production ID sequence. It records span differences for matching sequences even when result counts differ. For example, `oracle/success/success/duplicate/extra/span-0` identifies an extra copy and an incorrect span for action 0. Terminal differences record missing and extra characters, including at the first differing prefix. Two-parser mode compares the same two configurations on each candidate. For example, a change in enumeration order must preserve duplicates and the first differing pair of action IDs when available. A difference in expected terminals cannot turn into a difference in token positions. Build failures, panics and agreement never count. This check helps isolate a symptom. Inspect the two observations to confirm the cause.

Keep `grammar.rustylr` and `case.json` together with the failing revision. The JSON records the seed, configuration, original and reduced inputs and mismatch signature. Replay builds the saved grammar, prints the observations if they differ and exits successfully only when the signature matches. Only replay trusted cases because the grammar includes executable Rust code.
