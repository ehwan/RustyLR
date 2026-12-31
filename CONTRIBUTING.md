# Contributing to RustyLR

Issues and pull requests are welcome. For a parser bug, include a small grammar, the input, the expected result and the CLI and runtime versions. Run the commands below from the repository root.

Before proposing a design or optimization, check the [research log](research/README.md) for prior experiments, counterexamples and reasons to revisit an idea.

## Check a change

Use stable Rust and Python 3. Run tests for the code you changed and `cargo fmt --all -- --check`. Check affected examples, links and generated files. [CI](.github/workflows/bootstrap-test.yml) runs the full bootstrap suite on pull requests and pushes to `main`.

Run the full suite locally only when a narrower check cannot cover the change, for example to refresh generated files or reproduce a CI failure.

```sh
./scripts/bootstrap_test.sh
git diff
```

The script rewrites RustyLR's own parser and the [parser snapshots](scripts/diff) locally. Review the diff and include only relevant changes. CI checks the snapshots and compares the formatted parser with the committed file.

Bootstrap regenerates the parser twice per table layout, compares verified and ordinary output and runs grammar parsing tests with each resulting parser. The workspace step uses the ordinary feature set. Separate checks enable Lean for the generator tests and the integration grammars. It also checks that the default settings produce the same code as `--layout auto`. The suite runs the workspace and `no_std` tests, compares [seeded grammars](scripts/grammar-diff/README.md) and checks the documentation examples.

If a change affects a terminal image or the first parser tutorial, follow the [example maintenance instructions](example/diagnostics/README.md#maintaining-the-examples). The [animation scripts](scripts/lr_animation/README.md) generate the parsing animations separately.

### Verify LR table transformations

Build the [Lean checker](verification/README.md) before enabling `verification`, running the grammar comparison or starting the full bootstrap suite. The project pins Lean in [lean-toolchain](verification/lean-toolchain). With elan available, run these commands from the repository root.

```sh
(cd verification && lake build)
cargo test -p rusty_lr_parser --features verification --lib grammar::verification
cargo test -p rusty_lr --features derive,verification --test integration
```

Enable `verification` with `derive` on a macro dependency or with `build` on a build dependency. Cargo can resolve these separately. Building generators with `--all-features` also enables verification. The generators stop on failed checks even in release builds. Ordinary builds and generated parsers have no Lean dependency. See [certificate replay](verification/README.md) for exporting evidence, checking an existing parser and understanding the trust boundary.

Verification runs when the generator runs. Cargo may reuse a macro expansion or build script output after a change to the external checker alone. For a fresh check, rebuild the checker and use the CLI replay command in the verification guide or rebuild the consuming package.

## Reproduce a failure

- To compare generated parsers across grammar optimizations and table layouts, see the [grammar comparison guide](scripts/grammar-diff/README.md).
- The [chunk tests](rusty_lr/tests/chunks.rs) compare whole inputs with every partition of short inputs and 16 seeded partitions per long input. Cuts are UTF-8 byte offsets. Repeated offsets represent empty chunks. To replay a mismatch, use the reported seed (default 42).

```sh
CHUNK_SEED=42 cargo test -p rusty_lr --features derive --test chunks
```

## Check compatibility

CI [checks the checkout against the 5.1 baseline](scripts/compatibility/README.md). With the `v5.1.0` tag available locally, run the same check with `python3 scripts/check_compatibility.py`.

CI also checks the minimum supported Rust version separately from stable Rust. To run the checks used before [publishing](scripts/release.py), install the minimum toolchain first.

```sh
rustup toolchain install 1.101.0 --profile minimal
python3 scripts/release.py msrv
```

The MSRV check validates local package versions in the [real-language benchmark lockfile](benchmark/real/Cargo.lock) without requiring downstream sources. For full dependency resolution, [prepare those sources](benchmark/real/README.md#reproduce-a-run) and run `cargo tree --locked --manifest-path benchmark/real/Cargo.toml`.

For performance work, follow the [benchmark guide](benchmark/README.md). On the minimum toolchain, CI also compiles the [Bison comparison](benchmark/bison/README.md#reproduce) and tests the [LALRPOP fixtures](benchmark/lalrpop/README.md).

## Rehearse a release

From a clean checkout with the minimum toolchain installed, run

```sh
python3 scripts/release.py all --dry-run
```

The script accepts `-n` as shorthand for `--dry-run`. It copies tracked files into a temporary directory, bumps versions there, refreshes the benchmark lockfiles, runs bootstrap and MSRV checks, then runs `cargo publish --dry-run` for all six crates together. This lets Cargo check unpublished dependencies. The checks may access the registry. They never upload, stage, commit or tag. Temporary files are removed on success or failure.

Use `publish --dry-run` to check the current tracked files, including local edits, without bumping versions or running bootstrap. Both commands skip untracked and ignored files and reject tracked symlinks to keep writes inside the copy. The standalone `bump` command edits files in place and rejects `--dry-run`.
