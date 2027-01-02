# RustyLR binary releases

Each archive contains `rustylr`, `rustylr-verify`, [usage instructions](USAGE.md),
[notices](THIRD-PARTY.md), licenses and `BUILD.json`. The two programs communicate
over standard input. No Lean installation or verifier library is needed on the
user's machine. See [installation and search order](../../verification/README.md#install-the-verifier).

| Build host | CLI target | Verifier | Runtime dependencies |
| --- | --- | --- | --- |
| Ubuntu 22.04 x86-64 | `x86_64-unknown-linux-gnu` | GNU C++ | glibc, libgcc and libstdc++ compatible with that baseline |
| Windows x64 | `x86_64-pc-windows-gnullvm` | LLVM-MinGW | Windows system DLLs including UCRT |

Windows builds target the [UCRT ABI](https://doc.rust-lang.org/rustc/platform-support/windows-gnullvm.html).
A consuming Cargo project can use MSVC. The workflow tests this combination.
Windows 11 x64 and Ubuntu 22.04 x86-64 are the local test platforms. For direct
certificate paths, the verifier sets the [process UTF-8 code page](https://learn.microsoft.com/en-us/windows/apps/design/globalizing/use-utf8-code-page)
via an embedded manifest (Windows 10 version 1903 or newer). The Windows
executables are unsigned. Other architectures, musl and macOS need separate review.

## Build without publishing

Work from the committed revision on each native host. Use Git, Python 3.14
(with Zstandard support on Linux), curl and rustup. Linux also needs g++ and
binutils. Windows needs tar.exe, the Windows SDK with `um/icu.h` and the MSVC
build tools for the Rust host and consumer test. Run the following at the
repository root in Bash, using the native Windows Rust host on Windows.

```sh
export RUSTUP_TOOLCHAIN=1.101.0
rustup toolchain install "$RUSTUP_TOOLCHAIN" --profile minimal --target wasm32-unknown-unknown
# Windows only
# rustup target add x86_64-pc-windows-gnullvm
python -B -m unittest discover -s scripts/dist
python -B scripts/dist/build.py
```

Use `python3.14` if that is the local interpreter name. The build uses `git archive HEAD`,
a private temporary directory, the local Cargo cache and SHA-256-checked downloads
in `target/dist/cache`. It leaves the working tree's Cargo and Lake outputs alone.
Allow several GB for SDK extraction and builds. The first download includes the
Lean SDK (roughly 661 MB on Linux or 992 MB on Windows) and the Lean sources.
Windows also downloads LLVM-MinGW. No tool is installed globally by the script.

The tested archive and its `.sha256` file appear in `target/dist/out/`. A local
run or a manual Actions run adds `preview-<commit>` to its name. Archive timestamps,
compiler paths and host tools can change the bytes. Compare checksums against
the corresponding release.

## Release path

The [workflow](../../.github/workflows/release.yml) has no crates.io step. Only
release tags and manual runs build the archives. Manual runs produce Actions
artifacts. [PR CI](../../CONTRIBUTING.md#check-a-change) runs offline tests for
changes to packaging, its installation test or the Lean toolchain.
On a release tag push, both hosts validate `v<rusty_lr version>`, the convention of
[release.py](../release.py). The CLI has its own version recorded in `BUILD.json`.

Publication is **off by default**. Before enabling it, review a manual build and
its licenses, protect the release tags and configure reviewers for the
`github-release` environment if needed. Set the repository Actions variable
`RUSTYLR_PUBLISH_BINARIES` to `true` to enable automatic publication on future
release tag pushes in `ehwan/RustyLR`. Keep the variable unset for builds alone.

Only the final job has `contents: write`. It downloads the two artifacts without
checking out the repository, checks their digests and verifies that the tag still
points to the triggering commit. It attaches both archives and `SHA256SUMS` to a
draft using `gh release create --verify-tag`, checks the tag again and publishes
the draft. An existing release is never overwritten. A failed upload or edit can
leave a draft for a maintainer to inspect. Checksums detect corruption. They
do not authenticate the publisher independently of GitHub.

## What gets linked

1. [Pinned inputs](inputs.py) bind Lean 4.37.1 to its SDK and source revision.
   `lake build +Main:c.o` discovers the verifier's transitive modules in a new
   tree. The build requests their C objects separately and checks the proof-only
   library, `Audit.lean` and `ChoiceTests.lean`. A development `lake build` can
   still use the SDK's GMP-enabled runtime.
2. [The native link](verify.py) rebuilds the C++ runtime, minimal initializer,
   kernel, utility and library code with `LEAN_USE_GMP` **undefined**. Using
   `=0` still selects an `#ifdef` branch. Mixing objects compiled with different
   [integer layouts](https://github.com/leanprover/lean4/blob/v4.37.1/src/runtime/mpz.h)
   is unsafe. The shell and FFI compiler flag template are omitted. The stock
   [minimal initializer](https://github.com/leanprover/lean4/blob/v4.37.1/src/initialize/init.cpp)
   suffices for this executable, which never elaborates Lean source.
3. The only SDK archives supplied to the link are `libInit.a`, `libStd.a`,
   `libLean.a` (compiled Lean modules) and `libuv.a`. The allocator is rebuilt
   with the matching mimalloc header and alignment. CaDiCaL is disabled.
   Only [openssl.cpp](https://github.com/leanprover/lean4/blob/v4.37.1/src/runtime/openssl.cpp)
   uses Lean's no-OpenSSL branch. The two version queries return zero.
4. The build checks the archive trace, rejects GMP symbols and requires
   `lean::mpn_compare` before stripping. It then checks the x86-64 image and
   its dynamic imports. It unpacks the archive, compares file digests, runs
   [certificate tests](../../verification/verify.py) with the extracted pair
   and builds the calculator with the host Rust toolchain. The
   [installation test](../../verification/verify_bundle.py) isolates the search
   path, checks discovery failures, rejects changed evidence and exercises
   integers larger than 128 bits.

The SDK, C and C++ compilers, linkers, platform libraries, Rust toolchain and
runner remain trusted. The proof audit applies to the Lean definitions. The
binary and corruption tests give evidence about the native compilation.
They do not prove compiler correctness, verify user actions or inspect a
parser execution.

## License review and updates

[The notice collector](licenses.py) copies the relevant license texts into the
archive. Review changes to pins, source lists, linker inputs, toolchains and
license files together. Automated checks enforce the reviewed choices and
cannot decide new legal questions.

- The release-only [Cargo.lock](Cargo.lock) seeds a private workspace. Cargo can
  update local package versions. Registry versions, sources and checksums must
  match the pin. Refresh it from a clean workspace after reviewing dependency
  changes. The offline viewer is rebuilt with its [own lockfile](../../playground/wasm/Cargo.lock).
  Both resolved graphs, including build dependencies, are checked against
  allowed license expressions. Missing notices or unknown expressions fail
  packaging. Review `licenses/crates.json`, both lockfiles and the Rust standard
  library's `COPYRIGHT-library.html` in the extracted bundle.
- [Lean](https://github.com/leanprover/lean4/blob/v4.37.1/LICENSE) is Apache 2.0.
  Keep the [mimalloc MIT notice](https://github.com/microsoft/mimalloc/blob/v3.4.5/LICENSE)
  and [libuv notices](https://github.com/libuv/libuv/blob/v1.53.0/LICENSE-extra),
  including the BSD and ISC texts from the source files. The Lean SDK's
  aggregate notices cover a different set of components. The distributed
  verifier avoids the [GMP redistribution conditions](https://gmplib.org/manual/Copying.html)
  by excluding its code entirely.
- Linux uses replaceable system libraries and the [GCC runtime exception](https://gcc.gnu.org/onlinedocs/libstdc++/manual/license.html).
  The checked GNU libc startup code and permitted nonshared wrappers have
  explicit linking exceptions, including
  [pthread_atfork](https://github.com/bminor/glibc/blob/glibc-2.35/sysdeps/pthread/pthread_atfork.c)
  and [atexit](https://github.com/bminor/glibc/blob/glibc-2.35/stdlib/atexit.c).
- Windows includes LLVM notices and the [MinGW-w64 runtime notice](https://github.com/mingw-w64/mingw-w64/blob/6bbf64ca2c67b4571e8bd46024f6cdfe2f9c4875/COPYING.MinGW-w64-runtime/COPYING.MinGW-w64-runtime.txt).
  That notice flags uncertain terms for some Cephes math routines. The build
  checks the linked CRT members of both executables against a reviewed list
  excluding those routines. Review any new member against the pinned CRT
  sources before extending the list. No Microsoft redistributable is packaged.
