# Grammar differential tests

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

The test uses `none` with sparse tables as its reference. It checks all four optimization levels with both explicit table layouts. It compares the first parse against the first item of the full enumeration, then checks every result in order, including duplicates. Actions record their production and byte span in branch-local user data. Recovery records the span of `error`. Failures retain the offending token, logical index, byte span, expected terminals, branch data and action errors.

For the 63 bare words, including the empty string, the test also checks the result shared by all eight configurations against an independent count. It starts with one derivation each for `a` and `β` in `N0` and evaluates the seeded productions up to `N4` without using LR tables or generated parsers. An empty production contributes one derivation of the empty string. Concatenation multiplies the counts for each pair of words, and counts for the same word add up. A word absent from `N4` must fail. Every other word must succeed with exactly its derivation count.

The incremental check queries expected terminals before and after each successful feed. The test expands terminal classes to concrete characters, including a fallback representative (`!`). It uses `$` for EOF and `#` for the recovery symbol. State numbers and class indices can change across builds.

## Overlapping token patterns

Run `cargo test --manifest-path scripts/grammar-diff/Cargo.toml --test token_order` to compare a [fixed enum grammar](tests/token_order.rustylr) across the same eight configurations. The [reference match](tests/token_order.rs) follows [declaration order](../../SYNTAX.md#token-definition-must-defined). The test checks values, actions, rejection positions, wildcards and negated sets. Bootstrap runs it once, independently of the random seeds.

## Reproducing a failure

The runner prints each seed before starting Cargo, so a build failure also identifies its seed. It continues through the batch, then exits unsuccessfully if any comparison failed. The final log lists the tested GitHub commit and one command per failed seed. Check out that revision and run the printed command, for example

```sh
GRAMMAR_SEED=17 cargo run --manifest-path scripts/grammar-diff/Cargo.toml
```

The grammar and all eight generated modules are written to the build script's `OUT_DIR`. Use `cargo run -vv` to locate it. An `all configurations vs N4 derivations` failure means the parsers agreed but the independent count differed. The left side shows the observed result count and the right side shows the expected count. `None` means rejection. Shared errors in result order, actions, recovery or expected terminals can still pass.

## Reducing a mismatch

The reducer compares two parsers. It cannot reduce a shared count failure. Reproduce those failures with the seed command above. A saved or reduced grammar may differ from the seed, so probes skip the independent count.

When the comparison reports a difference between `none_sparse` and another configuration, pass the seed, the other configuration, the input and a new directory to [minimize.py](minimize.py). For example, if `speed_dense` disagrees on `xβaaaa` at seed 42, run

```sh
python3 scripts/grammar-diff/minimize.py reduce 42 speed_dense 'xβaaaa' /tmp/grammar-case
python3 scripts/grammar-diff/minimize.py replay /tmp/grammar-case
```

Use `''` for empty input. The first command exits without creating the directory if the original observations agree. Otherwise it tries deleting contiguous runs of characters and individual productions, pruning unreachable nonterminals. Each grammar change requires a rebuild. The search stops when neither kind of deletion preserves the mismatch. This gives a local minimum for the seeded template. It leaves Rust actions intact.

The reducer compares the same two configurations on each candidate. It keeps their outcomes (success, recovery, action rejection or syntax error) and the kind of difference. For example, a change in enumeration order must preserve duplicates and the first differing pair of action IDs when available. A difference in expected terminals cannot turn into a difference in token positions. Build failures, panics and agreement never count. This check helps isolate a symptom. Inspect the two observations to confirm the cause.

Keep `grammar.rustylr` and `case.json` together with the failing revision. The JSON records the seed, configuration, original and reduced inputs and mismatch signature. Replay builds the saved grammar, prints the observations if they differ and exits successfully only when the signature matches. Only replay trusted cases because the grammar includes executable Rust code.
