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

The [independent check](src/oracle.rs) expands the seeded productions from `N0` through `N4` without using LR tables or generated parsers. For each of the 63 words, including the empty string, it checks three inputs.

- The bare word must produce one result per derivation. Each result must return the original word and record the child actions from left to right followed by the parent action. Spans count UTF-8 bytes. For example, at seed 42 the empty `N2` between the two characters of `ββ` spans `2..2`.
- With an `x` prefix, the parser must finish every `Left` result before any `Right` result. Each branch has its own prefix action and the same derivations shifted by one byte.
- A trailing `!` must fail. For every rejected input in these three groups, the test finds the first prefix that cannot extend to an `N4` word after stripping any `x`. It checks the offending token, logical index and byte span, including EOF for incomplete words.

Within each branch, the independent check compares complete action sequences with multiplicity. The eight parsers also have to agree on enumeration order.

The incremental check queries expected terminals before and after each successful feed. The test expands terminal classes to concrete characters, including a fallback representative (`!`). It uses `$` for EOF and `#` for the recovery symbol. State numbers and class indices can change across builds.

## Overlapping token patterns

Run `cargo test --manifest-path scripts/grammar-diff/Cargo.toml --test token_order` to compare a [fixed enum grammar](tests/token_order.rustylr) across the same eight configurations. The [reference match](tests/token_order.rs) follows [declaration order](../../SYNTAX.md#token-definition-must-defined). The test checks values, actions, rejection positions, wildcards and negated sets. Bootstrap runs it once, independently of the random seeds.

## Reproducing a failure

The runner prints each seed before starting Cargo, so a build failure also identifies its seed. It continues through the batch, then exits unsuccessfully if any comparison failed. The final log lists the tested GitHub commit and one command per failed seed. Check out that revision and run the printed command, for example

```sh
GRAMMAR_SEED=17 cargo run --manifest-path scripts/grammar-diff/Cargo.toml
```

The grammar and all eight generated modules are written to the build script's `OUT_DIR`. Use `cargo run -vv` to locate it. A failure in `oracle.rs` means all eight parsers agreed but their shared observation differed from the independent expectation. Errors shared by all configurations can still pass for ordering within an `N4` branch, expected terminals, failed branch data and action errors, `y` inputs and all parenthesized inputs, including recovery.

## Reducing a mismatch

The reducer compares two parsers. It cannot reduce a shared failure against the independent check. Reproduce those failures with the seed command above. A saved or reduced grammar may differ from the seed, so probes skip the independent check.

When the comparison reports a difference between `none_sparse` and another configuration, pass the seed, the other configuration, the input and a new directory to [minimize.py](minimize.py). For example, if `speed_dense` disagrees on `xβaaaa` at seed 42, run

```sh
python3 scripts/grammar-diff/minimize.py reduce 42 speed_dense 'xβaaaa' /tmp/grammar-case
python3 scripts/grammar-diff/minimize.py replay /tmp/grammar-case
```

Use `''` for empty input. The first command exits without creating the directory if the original observations agree. Otherwise it tries deleting contiguous runs of characters and individual productions, pruning unreachable nonterminals. Each grammar change requires a rebuild. The search stops when neither kind of deletion preserves the mismatch. This gives a local minimum for the seeded template. It leaves Rust actions intact.

The reducer compares the same two configurations on each candidate. It keeps their outcomes (success, recovery, action rejection or syntax error) and the kind of difference. For example, a change in enumeration order must preserve duplicates and the first differing pair of action IDs when available. A difference in expected terminals cannot turn into a difference in token positions. Build failures, panics and agreement never count. This check helps isolate a symptom. Inspect the two observations to confirm the cause.

Keep `grammar.rustylr` and `case.json` together with the failing revision. The JSON records the seed, configuration, original and reduced inputs and mismatch signature. Replay builds the saved grammar, prints the observations if they differ and exits successfully only when the signature matches. Only replay trusted cases because the grammar includes executable Rust code.
