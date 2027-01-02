# What can RustyLR infer from a reduce action?

**2027-01-02 · Rust 1.101, WSL x86-64.** The initial trial used `881cf5d1`. The implementation builds on `5bee5d0b` and the [Lean style update](../../verification/STYLE.md) merged in `e5211271`. See the [grammar reference](../../SYNTAX.md#result-types) for the supported expressions.

A false read of a closure parameter caused a move error. Two length queries in a tuple caused thousands of avoidable allocations during backtracking. We addressed both by separating three questions. Which inputs are read? What type does the action return? When can the parser omit an action?

## Count the two parts of a split

Two starts from the [quantifier tests](../../rusty_lr/tests/integration/glr_dfs.rs) split a run of `a` at every internal boundary. The lazy start tries the shortest left side first. The greedy start reverses that order.

```rust
LazySplit((usize, usize)): first='a'+? second='a'+ { (first.len(), second.len()) };
GreedySplit((usize, usize)): first='a'+ second='a'+ { (first.len(), second.len()) };
```

The [list pass](../../rusty_lr_parser/src/grammar/emit/list.rs) already recognized length reads in local initializers. This equivalent source served as a positive control.

```rust
{
    let l = first.len();
    let r = second.len();
    (l, r)
}
```

The trial recognized tuple fields. The implementation checks every use of each private list, including shared wrappers and inlined actions. It can keep a count for repeated queries while leaving comparisons, error handling and other computations at the original reduction. A separate function taking two slices forces real vectors and supplies the allocation control.

On 512 tokens, `parse_all()` returned all 511 ordered pairs. The vector control matched the original direct spelling at every size. The new direct and local spellings matched each other for every sample. Each cell below counts context allocation requests.

| Start | API | Vector control | Direct queries | Local variables |
| --- | --- | ---: | ---: | ---: |
| Lazy | `parse()` | 27 | 17 | 17 |
| Lazy | `parse_all()` | 4,117 | 18 | 18 |
| Greedy | `parse()` | 2,081 | 1,058 | 1,058 |
| Greedy | `parse_all()` | 5,661 | 1,059 | 1,059 |

For enumeration, peak bytes fell from 15,300 to 13,752 on the lazy start and from 1,485,376 to 414,192 on the greedy start. Reproduce all three spellings from the repository root.

```sh
cargo run --release --manifest-path research/reduce-actions/Cargo.toml
```

The [driver](src/main.rs) uses fresh contexts and a counting allocator backed by `System`. It checks the first pair and every enumerated pair for lengths 16, 128 and 512. Five warmups precede 30 samples per case. The counters cover context allocations, including the default allocator growth path. Input preparation and the vector collecting answers use a separate allocator. Peak bytes count simultaneously live requested layouts, including temporary overlap during growth. These are allocation counts for two ambiguous starts. There is no throughput estimate.

The method name alone is insufficient. A trait implemented for `Vec<char, A>` can supply `fn len(self) -> usize`. In a two-token reproducer the original optimization returned 2 instead of the method's 1,234. A second counterexample imported the trait inside the action and called `len` in a `map_or` closure. A probe outside the block could not see that import.

The [generated probe](../../rusty_lr_parser/src/grammar/emit/list/queries.rs) has the same allocator bounds as the action. A closure that takes ownership of the vector needs drop. A borrowed capture allows the count when the element implements `Copy`. If Rust cannot rule out drop, the vector stays. The probe never executes the method. Local imports, opaque captures and another consumer needing the vector prevent rewriting. The count has inherent by-value methods so a blanket implementation for `Copy` types cannot intercept a call. The generator uses `Vec::len` for internal stacks because a consuming method on every `Vec<T, A>` would move the stacks too.

A consuming `fn len<R: Default>(self) -> R` can need an expected type. Copying the whole action into the probe fixed inference but introduced a compilation cycle (E0391) when the action instantiated its own parser. Its stack layout depended on the very constant being checked. The final probe takes expected types from direct results, tuple components and optional mappers. It shares these hints across lists with the same element type and queries. For a query inside a larger expression, method lookup can supply the usual `usize` or `bool` hint without constraining a different concrete return. A generic method whose result is determined only by another call may still need [an explicit trait call](../../SYNTAX.md#memory-use-for-repetitions).

## Check the existing benchmarks

The [layout comparison](../../benchmark/README.md#reading-a-layout-comparison) covered 42 inputs in each mode. Values are geometric mean speedups relative to `e5211271`. The native column uses offset zero from the same run. Each timed run used five warmups and 30 samples.

| Offsets | Pairs per offset | Mode | Native | All offsets |
| --- | ---: | --- | ---: | ---: |
| 0, 32 | 4 | First result | 0.9900× | 0.9930× |
| | | All results | 0.9935× | 0.9962× |
| | | Both | 0.9917× | 0.9946× |
| 0, 16, 32, 48 | 8 | First result | 1.0034× | 1.0016× |
| | | All results | 0.9996× | 1.0006× |
| | | Both | 1.0015× | 1.0011× |

These timings give little evidence of a general speedup. State counts were unchanged for all 84 cases, as were all 74 reported pairs of peak stack depths. The four-offset run measured user instructions separately at the native layout. Changes ranged from −0.18% to +0.08%. The largest combined slowdown was 1.47% for the first result of `json/small_compact`. It ran faster at offset 32. The two-offset run suggested slowdowns of 6.9% for `dangling_else/nested_64` and 5.2% for `ast_lang/ast_expr_heavy` in first-result mode. Both were within 0.2% of baseline on the longer run.

For `calc_u8/many_digits` and `calc_u8/flat_long_expr`, first results took about 1.1% longer across all four offsets. A repeat limited to `calc_u8` found 0.07% and 0.64% shorter times respectively. The direction varied across offsets on that repeat. State counts and peak stack depths were unchanged in both modes.

Two intermediate versions did regress. Rejecting every macro in a `let … else` hid an existing optimization in `large_dsl_sparse`, adding 42–44% elapsed time and 11.6–13.5% instructions. The pass now permits an independent failure block containing `unreachable!()`. Looking up a counter before checking for an empty input run then added 1.3–1.5% instructions on two JSON inputs. Selecting the accessor at compile time lets the parser defer stack access until it has a token.

```sh
cargo test -p rusty_lr_bench
compare=.agents/skills/rustylr-benchmark/scripts/compare_refs.sh
bash "$compare" e5211271 WORKTREE
bash "$compare" e5211271 WORKTREE --investigate
bash "$compare" e5211271 WORKTREE --investigate --filter calc_u8/
```

## Name resolution affects ownership

[Action analysis](../../rusty_lr_parser/src/nonterminal_info/action.rs) uses a shared Rust expression tree. This is the smallest ownership failure we found.

```rust
%tokentype char;
%start Root;
Root(String): x=Word { let id = |x: String| x; id($1) };
Word(String): c='a' { c.to_string() };
```

This failed with E0382. The closure's `x` was counted as a read of the grammar binding. Seeing both spellings, the [emitter](../../rusty_lr_parser/src/grammar/emit.rs) moved the positional `String` into a named alias before the body used `$1`. Renaming only the closure parameter to `y` made it compile.

The [regression tests](../../rusty_lr/tests/integration/actions.rs) now exercise the original spelling. Local patterns shadow a binding only inside their scope. The initializer and the failing arm of a `let … else` still see earlier bindings. Macro inputs, format captures and conditional declarations need conservative handling. Source spans can detect some expansion boundaries, but cannot establish Rust hygiene in general.

## Recover a hidden result type

The scan took every tracked `.rustylr` file plus direct `lr1!` invocations found by `syn` under `rusty_lr/tests`, `rusty_lr/examples`, `example` and `benchmark/examples`. It did not expand macro definitions. The 323 grammars contained 1,267 explicit action bodies. Of those, 160 lowered to identity, 401 custom actions allowed skipping an unused value and 706 required evaluation under the existing syntax check.

For each explicitly typed nonterminal carrying a value and having at least one explicit action, the [inference example](examples/inference.rs) replaces only its type with `_` in fresh grammar arguments. A success means grammar construction resolved a value type. The source revision is fixed so new tests do not change the denominator.

```sh
cargo run --manifest-path research/reduce-actions/Cargo.toml --example inference -- 5bee5d0b
```

The example reads the specified revision from local Git history and uses the generator in the current checkout. To compare another generator revision, copy this study directory into its checkout and run the same command from that repository root.

| Input | Grammars | Declarations tried | `5bee5d0b` | Initial trial | Implementation |
| --- | ---: | ---: | ---: | ---: | ---: |
| Grammar files | 43 | 142 | 28 | 32 | 97 |
| Inline examples | 16 | 32 | 4 | 8 | 18 |
| Inline tests | 264 | 426 | 106 | 167 | 244 |
| Total | 323 | 600 | 138 | 207 | 359 |

The [two inference phases](../../rusty_lr_parser/src/grammar/type_inference.rs) preserve the old forwarding priority. The trial added known literals, casts, locations, arrays and simple locals. The implementation follows the values used by the result, checks agreement across branches and alternatives, and rechecks direct recursion with an independent starting type. Unsuffixed integers and floats constrain the answer without selecting a default. The final four additions came from optional values in three benchmark grammars and a recursive array result in the DFS tests. Expansion limits stop nested aliases, generated tuples and generic types from growing without bound.

All 138 earlier results remained available. For the 221 additions, we compared the inferred and declared spellings after normalizing whitespace, final tuple commas and primitive qualification. All matched. We then applied those 221 substitutions together to copies of 38 files. Regenerating RustyLR's own parser with verification, building the affected examples and running the selected parser, integration, allocator, benchmark and no-std tests succeeded with 378 tests. This second check matters because changing two declarations can remove evidence that each used from the other.

An inferred type can be valid while changing the public result. In the [coercion test](../../rusty_lr/tests/integration/contracts.rs), replacing the declared slice reference `&'static [u8]` with `_` inferred the forwarded array reference `&'static [u8; 1]`. Keep explicit declarations authoritative. A result of `&'static [u8; 1]` can coerce to a slice at a typed boundary. A borrowed `@$` and an owned child location also have different types.

## What a compile-time check can establish

* [Generated checks](../../rusty_lr_parser/src/grammar/emit/action_checks.rs) preserve the original bindings and expected result for eliminated or specialized actions. An integer fold with two competing `into_iter` methods used to compile after the call disappeared. The original expression now gets Rust's ambiguity diagnostic.
* For `Root((char, char)): x='a' y='b' { (x, y) };`, the original Lean value check rejected deleting `y` from just the output reads and inputs. Removing it from both snapshots and clearing the terminal payload for `'b'` passed. The new [action read check](../../verification/Grammar.md#reads-in-reduce-actions) rejects both mutations. It accepted all 646 unmodified snapshots before and after optimization. An independent relation between arbitrary Rust source and its effects remains open.
* Retyping an action with `Infallible` as the error type cannot prove that the original never rejects. In a compiled counterexample, `return Decide::decide()` chose a trait implementation returning `Err("rejected")` under `Result<u8, &'static str>` and another returning `Ok(7)` under `Result<u8, Infallible>`. Both versions compiled.

## Other opportunities and limits

After `balanced` grammar optimization, eight production bodies retained a discarded result type. Seven contained a return, a question mark or a macro. The last built an `Rc` around a closure. This count excludes inlined helpers and conditional discards at individual gotos. It gives little evidence for broadly treating calls as skippable.

The original [liveness pass](../../rusty_lr_parser/src/grammar/optimize/data_liveness.rs) retained the recursive value in `Root: Chain! 'z'; Chain(char): xs=Chain 'b' { xs } | 'a';`. A Lean value fragment accepted dropping both identities and the terminal payloads. The implementation follows demand backwards from start results, merges and required computations. This removes the recursive payload in the reproducer. The recorded grammar and value requirements for the 323 existing inputs were unchanged, so the example establishes a missed optimization without estimating its frequency.

Keep free reads, result type, possible branch rejection, and permission to omit evaluation separate. A cast can reveal the output type even when its operand returns an error. A call with no visible rejection can still panic or diverge. Moving work past a sibling also requires preserving the order of actions. The [optimization contract](../optimization-contracts.md) describes the observations to preserve.
