# What can an optimized parser change?

**2026-12-31.** Review of `8aa56c5b` and the action and location experiment at `42943968`. Updated with the agreed result order, action and location contracts. The two experiments below describe the earlier implementations. Published behavior lives in the [grammar reference](../SYNTAX.md) and Rustdoc.

Compare the same grammar, start symbol, LR construction, inputs, explicit locations, API calls and user edits. Use `%optimize none;` as the reference after mandatory checks and normalization. Shared normalization or runtime defects still require an independent oracle. Switching between LR and LALR can change conflict resolution. For the same generated parser also compare [successful results across input boundaries](../RUNTIME.md#result-order).

## User data as an output

The current implementation keeps accesses to `data` and checks the data returned on every observed branch. There are two independent decisions for future optimization. Does a discarded computation have to perform its writes? Can a later action use state to decide its value or reject the input? The generator conservatively retains opaque Rust in either case. An omitted value alone never licenses dropping a possible `Err`.

These two complete grammars were run with derive and verification. In the first, the caller needs the list in the second component of the result.

```rust
%tokentype char;
%userdata Vec<char>;
%start Names;
Names: Name!+;
Name(char): x=['a'-'z'] { data.push(x); x };
```

With empty initial data, `parse("abc")` returned `((), ['a', 'b', 'c'])`. A contract allowing all three writes to disappear would also permit `((), [])`. Moving the list into the first component removes this dependency.

```rust
%tokentype char;
%start Names;
Names(Vec<char, $allocator>): Name+;
Name(char): ['a'-'z'];
```

With unit initial data, the result was `(['a', 'b', 'c'], ())`. Every element is now needed by the start symbol. A single final semantic value suffices for this example. It does not expose a partial list between incremental calls or recover one from a failure.

The [self grammar](../rusty_lr_parser/src/parser/parser.rustylr) currently accumulates rules, directives and recovered diagnostics in `GrammarArgs`. [Its caller](../rusty_lr_parser/src/grammar/input.rs) takes the second component of the result. A migration could return a rule, directive or diagnostic from each line and collect them at the root. The lexer also uses a span manager while feeding tokens. Preserve this incremental state and error locations separately.

The [C fixture](../benchmark/grammars/c_ambig_glr.rustylr) has a different dependency. It consults earlier typedefs to reject either the type or expression interpretation of an identifier. If reductions cannot read state to choose a result, a later pass must filter the competing interpretations using a symbol table, or a contextual token provider must supply the classification. Moving the list of typedefs to the final result alone cannot reproduce early pruning.

## Observations to preserve

| Boundary | Preserve | Freedom within the boundary |
| --- | --- | --- |
| Recognition | First matching token declaration, accepted inputs, recovery vs ordinary success, precedence, `%dprec`, greedy and lazy choices. | State numbering, table layout, internal shifts and representation of generated patterns. |
| Semantic results | Each reachable result and its branch data together, including duplicates and the order of items in lists and tuples. | Skip unused construction only if no rejection, observable state change or other dependency can be lost. External logging and call counts alone do not constrain that choice. |
| Action rejection | `Err` and `?` reject that path even under `!`. Preserve pending siblings, their original data and the observable order of dependent actions. | Avoid exploring impossible alternatives. Do not introduce speculative user actions on new paths. A callback that merely appears to produce a value can reject via a macro. Treat opaque code conservatively. |
| Incremental calls | Data visible on the active branch at each return to the caller. Apply caller edits to that branch only. Restore the saved snapshot on backtracking. | Compression and replay may hide intermediate states inside a call. |
| Failure and recovery | An actual failure with its own token, logical index, span, reason and branch data, and recovery from `NoAction` with the correct unwound span. Respect invalidation and reset. | State IDs and rendering can change. Batch preview may change which failures are reported. Compare like schedules first. |
| Enumeration | For one generated parser, batch and incremental input agree on successful enumeration, including the first result. Keep all successes including equal values. Dropping the iterator skips unexplored work. | Across builds the order of unranked ties is free. Checkpoint counts, read-ahead and buffer sizes are internal. |
| Merging | Same nonterminal, token interval and shared prefix. Merge inner groups first. Fold each candidate with its current data before continuing. Preserve the merged position and never retry its members. Keep all packed trees when enabled. | No fixed fold order or physical call count. A non-associative or non-commutative fold can select different results, affecting even a later rejection. |
| Spans | Child order and equivalent positions wherever observed. A unit production forwards its child. Infer empty positions from the preceding end. Preserve explicit EOF and the interval consumed by recovery. | Reuse equivalent spans and regroup associative joins. Ignore empty derivations when covering real tokens. A zero-width shifted token still contributes. |
| Trees | Preserve token order, user-visible nodes and all packed alternatives of a merge. | Generated grouping and the time at which stack snapshots show it can change. |
| Queries | [CFG simulation](../rusty_lr_core/src/parser/nondeterministic/dfs/query.rs) includes replayable checkpoints and invokes no actions. Keep syntactic expectations distinct from semantic acceptance. | An alternative simulated as viable can later return `Err`. |
| Resources | Memory safety, valid ownership, fallible API behavior and the documented failure state. | No exact clone, drop, allocation or stack counts. Check asymptotic growth separately. Different layouts can exhaust a finite allocator at different points. |

## Two small observations

**An edit between calls makes timing visible.** For `S: A 'b' 'c'` let `A: 'a'` increment a counter in `data` and let the action on `S` return the counter. Start at zero. After feeding `a` and `b` the counter was 1. After `*ctx.userdata_mut() *= 10` and parsing `c`, the result and data were both 10. Deferring the increment until after the edit would yield 1. The [active branch API](../rusty_lr_core/src/parser/nondeterministic/dfs.rs) makes this difference observable even without logging.

**A former discrepancy at gaps.** Use a `Range<usize>` location with a gap between `p` at `1..2` and `x` at `7..8`. Collect the span of each alternative, then append the span observed by the merge.

```rustylr
%tokentype char;
%location std::ops::Range<usize>;
%start S;
%merge A {
    let mut spans = lhs;
    spans.extend(rhs);
    spans.push(@$.clone());
    spans
};
S((Vec<$location>, $location)): 'p' A { (A, @A) };
A(Vec<$location>): 'x' { vec![@$.clone()] }
                 | Empty 'x' { vec![@$.clone()] };
Empty: ;
```

At `42943968` both `none` and `speed` returned `([2..8, 7..8, 2..8], 2..8)`. The empty reduction is at `2..2`. The [merge implementation](../rusty_lr_core/src/parser/nondeterministic/dfs/merge.rs) takes the leading branch's span. Associativity alone cannot make these alternatives agree. A second run at `6a4439f9` used values 1 and 2, `%merge A { lhs + rhs };` and a parent returning `(A, @A)`. It produced `(3, 2..8)`. If the other span became the representative, the parent would observe `(3, 7..8)` even though addition is commutative. No reordering was observed.

Under the [current contract](../SYNTAX.md#location-tracking) both alternatives produce `7..8`. The empty child itself still has span `2..2`. The [regression tests](../rusty_lr/tests/integration/contracts.rs) exercise that distinction and compare all input splits.

## Boundaries for verification

1. **Ties.** Preserve explicit ranking and the multiset of successful pairs across optimizations. For a fixed generated parser compare the full order across input splits. Caller edits target the active branch. They can change which values result when tie order changes.
2. **Merges.** Compare the logical participants with multiplicity. Order-independent results require user operations that are associative and commutative on both values and data. A parent can observe a choice of representative if recovery introduces distinct spans.
3. **Failed paths.** Check the data of every exposed failure. No parser has to invent failures for paths it did not visit. The position, membership, order and multiplicity may change. Compare the [expected classes](../SYNTAX.md#reporting-failures) against the reported stacks for each diagnostic separately.
4. **User Rust.** Treat traces, externally shared mutations, panics, divergence and reference-count observations as unsuitable for computing portable parse results. A `Clone` of shared mutable data does not isolate branch edits. The [item lifetime regression](../rusty_lr/tests/integration/optimizations.rs) originated in `b09e29d6` when bounding repetition stack growth. Keep it as a warning about changed retention, without promising a lifetime for every intermediate value.
5. **Generated Rust and diagnostics.** Type-check elided actions with their original binding types. Require embedded macros to expose their grammar dependencies explicitly. Keep declared types and binding semantics. Review changes to generated trait bounds and auto traits such as `Send` and `Sync`. State numbers, conflict reports and warning counts can depend on the optimized grammar, while lint policy must leave parsing unchanged.

### Two observable differences between optimization levels

The examples below used `%tokentype char;` and `%start S;`. They distinguish stable results from properties of the generated representation.

- **Named forwarding nodes.** For `S(char): a=A 'x' { a }; A(char): 'a';`, the generated `NonTerminals` enum includes `A` with `none` and omits it with `balanced`. A tree snapshot cannot show the same named node in both. Decide whether a pure forwarding rule counts as a meaningful node before requiring tree equality.
- **Auto traits.** For `S: Item!; Item(Option<std::rc::Rc<u8>>): 'x' { None };`, a bound `SContext: Send` fails under `none` (E0277) and passes under `balanced`. The elided expression still type-checks. Its type disappears from the stored stack. Requiring identical auto traits would constrain storage optimizations even when no value is ever used.

## Implications for validation

Compare ordered transitions and terminal classes after the grammar is fixed. Check action demand before discarding values. A row correspondence alone cannot justify a changed production or prove a Rust callback pure. Check user-visible tree nodes, termination and resource growth separately from the LR table. A valid identity map can also hide a disabled pass. Keep a small progress witness per optimization and negative tests that corrupt evidence.

The [grammar differential harness](../scripts/grammar-diff/README.md) already compares ordered outcomes across layouts and optimization levels. Keep that stronger signal to detect unexpected changes. A change in unranked tie order alone can still meet the contract. Use execution tests for generated Rust, merge spans, checkpoint edits, error reporting and allocator behavior that static checks do not cover.
