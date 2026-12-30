# Contributing to RustyLR

Issues and pull requests are welcome. For a parser bug, include a small grammar, the input, the expected result and the CLI and runtime versions. Run the commands below from the repository root.

## Check a change

Use stable Rust and Python 3. Run the bootstrap suite before submitting changes.

```sh
./scripts/bootstrap_test.sh
cargo fmt --all -- --check
```

The script regenerates RustyLR's own parser under several table layouts and checks that generating it again produces identical code. It refreshes the [parser snapshots](scripts/diff), runs the workspace and `no_std` tests, compares [seeded grammars](scripts/grammar-diff/README.md) and checks the documentation examples. Review the generated changes with `git diff`.

If a change affects a terminal image or the first parser tutorial, follow the [example maintenance instructions](example/diagnostics/README.md#maintaining-the-examples). The [animation scripts](scripts/lr_animation/README.md) generate the parsing animations separately.

## Reproduce a failure

- To compare generated parsers across grammar optimizations and table layouts, see the [grammar comparison guide](scripts/grammar-diff/README.md).
- The [chunk tests](rusty_lr/tests/chunks.rs) compare whole inputs with every partition of short inputs and 16 seeded partitions per long input. Cuts are UTF-8 byte offsets. Repeated offsets represent empty chunks. To replay a mismatch, use the reported seed (default 42).

```sh
CHUNK_SEED=42 cargo test -p rusty_lr --features derive --test chunks
```

## Check compatibility

CI [tests both generators against both runtimes](scripts/compatibility/README.md). With the `v5.1.0` tag available locally, run the same check with `python3 scripts/check_compatibility.py`.

CI also checks the minimum supported Rust version separately from stable Rust. To run the checks used before [publishing](scripts/release.py), install the minimum toolchain first.

```sh
rustup toolchain install 1.101.0 --profile minimal
python3 scripts/release.py msrv
```

For performance work, follow the [benchmark guide](benchmark/README.md). CI also compiles the separate [Bison comparison workspace](benchmark/bison/README.md#reproduce) on the minimum toolchain.
