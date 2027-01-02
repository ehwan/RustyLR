# Verifying the grammar parser during generation

A grammar is already a concrete input to the RustyLR parser that reads
grammar files. A verified CLI generation, build script or proc macro checks
that run before returning generated code. This also works for grammars
whose *generated* parser will have conflicts, recovery or Rust actions.

## What happens during a build

1. The grammar lexer records the original pattern number, the column
   chosen by the generated Rust matcher and the active state and chain
   offset after each feed. It also records a candidate separately from
   the parser's answer to a lexer query. A negative answer must select
   the correct fallback, such as an opening parenthesis in place of a
   compound group. The grammar parser itself denies unresolved conflicts.
2. [Lean](RustyLR/Frontend.lean) checks each observation on the
   [decoded grammar parser](RustyLR/FrontendModel.lean), including the
   virtual start and EOF. An unanswered probe, an inconclusive search
   (one million actions per lookahead) or an observed recovery cannot
   justify accepting the input. Ordinary syntax diagnostics still use
   the usual recovery path.
3. The generator submits this report and the [translation](README.md#what-the-verifier-proves)
   in one invocation. Both must pass and the generator checks the response.
   A present but incompatible verifier fails the build. The existing
   optional missing-verifier policy and `--require-verification` still apply.

The extra input report is local to the build. Saved version 4 certificates
remain byte-for-byte translation records. Standalone replay and low-level
generation from programmatically assembled arguments can check the
translation without a grammar input. The low-level generator still requires
an explicit verifier acknowledgement. The CLI, build scripts and opted-in
macros reject missing input observations. Use `--verify-certificate` with the
grammar and generated Rust to repeat the live checks. Ordinary macros,
analysis and the language server do not opt in through feature unification.
Applications need no new Cargo feature or runtime calls.

## What the proof assumes

`Frontend.recognition` proves that the recorded word belongs to the
original grammar of grammar files, conditional on the checked table
projection matching a valid self certificate. The release checks this
premise during bootstrap. The model identifier detects version skew. It
is a diagnostic, not an authentication mechanism.

Rust supplies the tokenization, candidates, positions and pattern outcomes.
An identifier's spelling, source spans and arbitrary Rust inside groups
are outside the syntax check. The two checks have distinct conclusions.
The private observation travels with the parsed arguments, but the verifier
does not prove that the Rust reductions constructed the right arguments
or that a substituted valid report and a valid translation have the same
source. Standalone certificates also cannot predict which inputs will be
provided to the generated parser. See [syntax paths](Paths.md) for
per-input evidence on that parser.

## Bootstrap and model updates

[Bootstrap](../scripts/bootstrap_test.sh) saves a fresh certificate for
each table layout. It installs and recompiles that parser, repeats the
verified CLI check, and [runs](bootstrap.py) the self grammar and four
other inputs through the real lexer. Together they must cover every
pattern and the fallback. The test uses `begin_strict_witness` and
`accept_with_witness` so it cannot recover. Its choices must be empty.
The `bootstrap-verification` test additionally observes successful
reductions including list folds. It records a zero at each successful
shift boundary, including virtual start and EOF, and one plus the emitted
rule number for each reduction. These are the decoded table's moves,
before reconstructing any hidden source nodes.

`rustylr verify bootstrap CERT REPORT` verifies the projection
against that exact certificate, checks the live observations and
compares the complete move sequence. `Frontend.bootstrap_sound` connects
the result to the accepting path. Mutation controls cover missing moves,
wrong columns, offsets, query decisions and recovery.

After changing `parser.rustylr` or a transformation that changes its
decoded machine, update the lexical pattern list and the fallback policy
if needed. Run the following from the repository root.

```sh
python3 -B verification/refresh_frontend.py
```

The refresh stages a statically verified self build using the previous
parser. It generates the [projection](RustyLR/FrontendData.lean) and
[matching identifier](../rusty_lr_parser/src/parser/frontend.id), rebuilds
the verifier, requires live input verification and byte-identical
certificates, then runs the execution checks. It restores the three
original artifacts if a step fails. Review the generated parser, model
and identifier together. The test-only staging entry point is absent
from the shipping generator.
