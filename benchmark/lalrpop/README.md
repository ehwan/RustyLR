# Paired expression parsing with RustyLR and LALRPOP

How long does each generated parser take to turn the same tokens into a
located syntax tree? The [RustyLR grammar and driver](src/main.rs) and
[LALRPOP grammar](src/expr.lalrpop) use the same left-recursive productions
for addition, multiplication and grouping. Each expression has one parse.
This independent workspace keeps LALRPOP out of the regular benchmark build.

## Reproduce

From this directory, use Rust 1.101 or newer. Run on an idle machine.
The Linux example uses `taskset` to pin each process. Choose two allowed
logical CPUs. The commands create a new directory for the samples.

```sh
(
    set -e
    dir=${CARGO_TARGET_DIR:-target}
    cargo test --locked --target-dir "$dir"
    cargo build --release --locked --target-dir "$dir"
    out="$dir/trials"
    mkdir "$out"
    git rev-parse HEAD > "$out/revision"
    git status --porcelain > "$out/status"
    git diff HEAD > "$out/changes.patch"
    rustc -Vv > "$out/compiler"
    lscpu > "$out/cpu"
    uname -srmo > "$out/os"
    for run in 1 2 3 4 5 6; do
        for cpu in 4 10; do
            taskset -c "$cpu" "$dir/release/rustylr-lalrpop" > "$out/$cpu-$run.tsv"
        done
    done
)
```

Keep any nondefault build flags, allocator settings and relevant untracked
sources with the samples. Both parsers run in the same release binary with
the same global allocator and default parser settings for external tokens.

## What is checked

* `flat` joins 128 copies of `12 + 3 * 456` with addition (767 tokens).
  `nested` wraps `42` in 96 layers of `12 * ( … + 345 )` (577 tokens).
* Before warmup, both full trees must match, including numeric values,
  grouping and the half-open byte range of every node. A hand-written tree
  checks precedence and associativity independently. Six invalid inputs
  check the first unexpected token and span or the position of EOF.
  Diagnostics and recovery differ across parsers, so failures are untimed.
* Tests also compare all 781 sequences of zero to four tokens over the five
  token kinds and verify that RustyLR enumeration yields exactly the one
  expected tree for each measured input.

## Reading a sample

Both parsers read the same prebuilt slice of `(start, token, end)` triples.
RustyLR maps them to `(token, start..end)` as it iterates. Each call includes
a fresh context or parser, input iteration, parsing to EOF, AST construction
and destruction. Both grammars allocate one box per tree edge. Internal stack
storage and growth costs can differ and remain in the measurement. Parser
generation, tokenization, verification and output are outside the timer.

Each TSV row pairs two batches of 16 parses. Divide each nanosecond column
by `parses` for time per parse. The first parser alternates on every pair.
Each case discards six warmup pairs and records 30 pairs. For each case and
CPU, inspect both orders. For a relative comparison take the median of the
paired `rustylr_ns / lalrpop_ns` ratios within each process. Check the spread
of those medians across processes before interpreting differences.

These samples cover two shapes of one grammar and one binary layout.
Allocation, CPU load and [code layout](../README.md#reading-a-layout-comparison)
can affect the result. The [Bison workloads](../bison/README.md) and
[downstream parsers](../real/README.md) use different inputs and actions.
Keep their measurements separate.
