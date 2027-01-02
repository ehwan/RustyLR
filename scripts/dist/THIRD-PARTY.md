# Distribution notices

RustyLR is available under the MIT or Apache 2.0 license. See `LICENSE-MIT` and
`LICENSE-APACHE`. Keep the accompanying notices with the binaries. The platform
and source pins for this archive are in `BUILD.json`.

## Generator and offline viewer

`licenses/crates.json` lists the non-development dependency graphs for the
native CLI and its embedded WebAssembly viewer, including build tools. Their
Cargo lockfiles and upstream notices are under `licenses/`. We select MIT where
offered, retain the Unicode terms for Unicode data and use Apache 2.0 for
Apache-only dependencies. Rust standard library notices and accompanying license
texts are in `licenses/rust/`. Some upstream files also cover examples, tests
and other targets outside these binaries.

## Verifier

- Lean 4.37.1 (Microsoft Corporation, Lean FRO and contributors), Apache 2.0.
  The build uses Lean's internal integer implementation, minimal initialization,
  disabled CaDiCaL and the no-OpenSSL version queries. Lean sources are compiled
  without source edits. The package contains no compiler, Lake, GMP or OpenSSL
  runtime. See `licenses/lean/`.
- mimalloc 3.4.5 (Microsoft Corporation and Daan Leijen), MIT. See `licenses/mimalloc/`.
- libuv 1.53.0, MIT, including Joyent and Node contributors. The FreeBSD tree
  header by Niels Provos uses BSD-2-Clause. The address conversions are covered
  by the Internet Systems Consortium notice. See `licenses/uv/`.

## Platform components

**Linux** uses the system's dynamically linked GNU C Library (LGPL 2.1 or
later), libstdc++ and libgcc (GCC Runtime Library Exception). The system
libraries remain replaceable with compatible versions. Modification for
personal use and reverse engineering for debugging such modifications are
permitted. Linux packages include distribution notices and the LGPL in
`licenses/linux/`. GCC license and exception texts accompany the Rust notices.

**Windows** uses the operating system's Universal C Runtime and Windows system
DLLs. The archive includes code from the MinGW-w64 runtime and LLVM's libc++,
ABI, compiler runtime and unwinder. See `licenses/mingw/` and `licenses/llvm/`
for the runtime's component notices and the Apache 2.0 license with LLVM
exceptions. No Windows system DLL, Visual C++ redistributable or SDK is bundled.
