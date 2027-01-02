# Contributing to RustyLR

Issues and pull requests are welcome. For a parser bug, include a small grammar, the input, the expected result and the CLI and runtime versions. Run the commands below from the repository root.

Before proposing a design or optimization, check the [research log](research/README.md) for prior experiments, counterexamples and reasons to revisit an idea.

## Check a change

Use stable Rust and Python 3. Run tests for the code you changed and `cargo fmt --all -- --check`. Check affected examples, links and generated files.

Every pull request to `main` reports [CI required](.github/workflows/bootstrap-test.yml). The [selection script](scripts/ci.py) compares the proposed merge with its base and selects bootstrap, minimum Rust version, Playground and offline packaging checks. All selected checks must pass. Most documentation changes need no builds. Bootstrap checks the tutorials in the root and diagnostics READMEs.

On `main`, CI skips repeat tests when the push matches a merged PR, the latest required check passed and the merged tree matches the PR head. Direct pushes, merges with additional changes and unconfirmed merges run the checks for the changed files. Only changes to [Playground inputs](playground/README.md) trigger automatic deployment. To test the selection rules locally, run `python3 -B scripts/test_ci.py`.

Run the full suite locally only when a narrower check cannot cover the change, for example to refresh generated files or reproduce a CI failure.

```sh
./scripts/bootstrap_test.sh
git diff
```

The script rewrites RustyLR's own parser and the [parser snapshots](scripts/diff) locally. Review the diff and include only relevant changes. CI checks the snapshots and compares the formatted parser with the committed file.

Bootstrap regenerates the parser twice per table layout, compares verified and ordinary output and [checks the rebuilt parser's execution](verification/Frontend.md#bootstrap-and-model-updates) on the self grammar and lexer fixtures. The workspace step uses the ordinary feature set. Separate checks enable Lean for the generator tests and the integration grammars. It also checks that the default settings produce the same code as `--layout auto`. The suite runs the workspace and `no_std` tests, compares [seeded grammars](scripts/grammar-diff/README.md) and checks the documentation examples.

If a change affects a terminal image or the first parser tutorial, follow the [example maintenance instructions](example/diagnostics/README.md#maintaining-the-examples). The [animation scripts](scripts/lr_animation/README.md) generate the parsing animations separately.

### Verify LR table transformations

For changes to Lean sources, follow the [Lean style guide](verification/STYLE.md) and run its [checks](verification/STYLE.md#checks).

The CLI and build scripts check generated parsers automatically when [`rustylr-check`](verification/README.md#build-and-replay) is available. The grammar comparison, the full bootstrap suite and the generator's `verification-tests` require it. With elan installed, run these commands from the repository root.

```sh
(cd verification && lake build)
export RUSTYLR_CHECKER="$PWD/verification/.lake/build/bin/rustylr-check"
cargo test -p rusty_lr_parser --features verification-tests --lib
cargo build -p rustylr
python3 -B verification/check.py target/debug/rustylr
```

The generator unit tests also check intermediate stages of incomplete grammars. The [verification guide](verification/README.md) explains build-script and macro behavior, replay and what the checker trusts.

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

For the standalone CLI and checker, follow the [binary release guide](scripts/dist/README.md).
The manual GitHub Actions run builds and tests both archives without publishing.
The Cargo release rehearsal below covers crates.io packages.

From a clean checkout with the minimum toolchain installed, run

```sh
python3 scripts/release.py all --dry-run
```

The script accepts `-n` as shorthand for `--dry-run`. It copies tracked files into a temporary directory, bumps versions there, refreshes the benchmark and Playground lockfiles, runs bootstrap and MSRV checks, then runs `cargo publish --dry-run` for all six crates together. This lets Cargo check unpublished dependencies. The checks may access the registry. They never upload, stage, commit or tag. Temporary files are removed on success or failure.

Use `publish --dry-run` to check the current tracked files, including local edits, without bumping versions or running bootstrap. Both commands skip untracked and ignored files and reject tracked symlinks to keep writes inside the copy. The standalone `bump` command edits files in place and rejects `--dry-run`.

### Package the VS Code extension locally

The VS Code extension has its own version. Rust releases update
`rustylr.requiredServerVersion` to match the CLI. Publishing a new extension
also needs a new extension version.

From the repository root, use Node.js 22 or newer and npm. The following
commands build only the extension. Pick one.

```sh
python3 scripts/release.py vsix              # rebuild the current version
python3 scripts/release.py vsix patch        # 0.2.1 -> 0.2.2
python3 scripts/release.py vsix minor        # 0.2.1 -> 0.3.0
python3 scripts/release.py vsix minor -n     # test a bump and discard it
```

The script copies tracked extension files into a temporary directory,
runs `npm ci` and packages the compiled bundle with `@vscode/vsce`. npm may
download tools and dependencies. A successful bump updates `package.json`,
`package-lock.json` and `dist/extension.js` in `editors/vscode-rustylr`.
Review and commit those changes yourself when running `vsix` separately.

The local output is `target/vsix/rustylr-lsp-<version>.vsix`. The `vsix`
command never runs Cargo, commits, tags or publishes. Use **Extensions: Install
from VSIX** in VS Code to test it. Marketplace publication is separate, and
the GitHub binary workflow only attaches the CLI and checker packages and checksums.

For a combined Rust release, interactive `all` asks once before editing files.
Press Enter to skip the extension or select `patch` or `minor`. Specify
`--vsix skip`, `--vsix patch` or `--vsix minor` to bypass the prompt.
Noninteractive runs and dry runs default to skipping the extension.

```sh
python3 scripts/release.py all --dry-run --vsix minor
```

A real `all` run builds the selected VSIX before publishing crates to crates.io
and includes the extension changes in the Rust release commit. The script
creates only the Rust version tag. The dry run discards the VSIX and all edits.
