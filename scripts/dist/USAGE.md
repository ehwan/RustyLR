# RustyLR with the Lean verifier

Extract the entire archive. Keep `rustylr` and `rustylr-verify` together in a directory
you trust. On Windows the names end in `.exe`. Both programs run on the build host.
The verifier needs no Lean installation. The parser you generate needs neither program.

Add that directory to `PATH` using its absolute path. Then run the following with your
RustyLR grammar.

```sh
rustylr --require-verification parser.rustylr parser.rs
rustylr --emit-certificate parser.json parser.rustylr parser.rs
rustylr verify stack-depth parser.json
rustylr --verify-certificate parser.json parser.rustylr parser.rs
```

The CLI prefers the companion over the user installation and `PATH`.
Cargo build scripts look for a compatible user installation before `PATH`.
Run `rustylr verify status` to see the user installation and the CLI selection.
An absolute `RUSTYLR_VERIFY` overrides discovery for both. The verifier receives
your grammar and action text. Only select executables you trust. A missing verifier
normally produces a warning. Use `--require-verification` to require it.

`BUILD.json` identifies the revision, individual package versions, host target,
native inputs, dynamic dependencies and executable digests. The release tag
follows the `rusty_lr` library version. Use the matching generator and verifier.

See [the verification guide](https://github.com/ehwan/RustyLR/blob/main/verification/README.md)
for the scope of the certificate. It checks parser generation. It does not
certify a particular parse or the effects of user Rust code.

Redistributions should retain the two RustyLR licenses, `THIRD-PARTY.md` and `licenses/`.
