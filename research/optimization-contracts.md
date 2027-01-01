# What can an optimized parser change?

**2026-12-31.** Review of `8aa56c5b` and the action and location experiment at `42943968`. Updated with the agreed result order, action and location contracts. Published behavior lives in the [grammar reference](../SYNTAX.md) and Rustdoc.

Compare the same grammar, start symbol, LR construction, inputs, explicit locations, and API calls. Use `%optimize none;` as the reference after mandatory checks and normalization. Shared normalization or runtime defects still require an independent oracle. Preserve conflict resolution when comparing state optimizations. For the same generated parser also compare [successful results across input boundaries](../RUNTIME.md#result-order).

## Target contract for synthesized values


For a fixed production, a reduction is a deterministic function

```text
(child semantic values, child locations, reduction location)
    -> Result<parent semantic value, reduction error>
```

All semantic inputs are explicit. This is an S-attributed grammar with source positions supplied by the parser. A token can carry a value from the lexer. The reduction location matters even for an empty production. The allocator handle remains available to construct values. Capacity, allocation order, addresses, object lifetimes, `Clone` and `Drop` timing, global mutation and callback counts cannot determine the value or rejection. Allocation failure retains its own runtime error path. Rust syntax and table certificates alone cannot establish these assumptions about user code.

| Boundary | Target guarantee |
| --- | --- |
| Values | An action can read its children and their positions and build a new value, including by mutating an owned child. Reading another branch or a mutable session to choose a value or reject is outside the contract. |
| Rejection | An action returning `Err` or using `?` rejects its path, including in an empty rule or under `!`. Alternatives remain available. Only a missing grammar action can start panic recovery. |
| Elision and reuse | The optimizer can skip unneeded construction and share equivalent computations when all observable outcomes are preserved. A discarded result alone cannot justify dropping an unknown rejection. A log line may disappear. A guaranteed diagnostic, if introduced, must be accounted for. |
| Incremental input | Retain ordinary grammar and stack queries. Queries such as `expected_token_str()` inspect grammar possibilities without executing user actions, so a subsequent action can still reject. |
| Successful enumeration | Fix the generated parser, start symbol, tokens, locations and EOF. Given sufficient storage and no caller intervention, batch and incremental calls return the same successful values in order, including duplicates. The first result agrees with the first item of lazy enumeration. Unvisited alternatives need no actions. Across builds, equally ranked ties may change order. |
| Merge | Combine child results of all participants with the existing grouping, multiplicity and location rules. The contract prescribes no universal fold order or physical invocation count. Input partitioning must preserve observable merge results within one generated parser. Across builds, a different fold order can change an order-sensitive result and later rejection. |
| Failure | Keep a real failure's reason, token, logical index and location. Return explicit action error payloads where applicable. No caller state is attached. There is no promise to enumerate every failed path or preserve every diagnostic choice across input schedules. |
| Positions and trees | Existing location laws, the distinction between empty derivations and shifted tokens, recovery spans, explicit priorities and observable tree behavior remain in force. |

A successful parse returns the start value. Return any diagnostics with that value. A rejected action can also attach details to its own error.

### Moving the useful work

* Remove demonstration counters. [The grouping example](../rusty_lr/examples/groupings.rs) compares actual results. A grouping's multiplicity is a mathematical property of the parse, independent of how many callbacks run.
* Thread information through an explicit prefix. [The pattern example](../rusty_lr/examples/shared_values.rs) combines the previous pattern's table with a new item. The check happens when both operands are available. A rewrite can therefore change the point of rejection. Treat that as a grammar migration, never as a generally valid optimization.
* Put an interpretation name in the [date debugger's](../rusty_lr/examples/debugger.rs) returned value or rejection. Before that reduction, syntax errors have no interpretation label.
* [RustyLR’s own grammar](../rusty_lr_parser/src/parser/parser.rustylr) accumulates directives, rules and their diagnostics in an explicit prefix. The lexer owns the span table, so a fatal failure can still identify a source location.

### Recovery and diagnostic lifetime

Consider these two inputs to the [JSON example](../example/json/src/parser.rustylr). In both cases the last question mark causes the outer object to recover.

| Input | Inner diagnostic | Outer diagnostic |
| --- | --- | --- |
| `{"a":{?},?}` | `6..7` | `1..10` |
| `{"a":{ },?}` | none | `1..10` |

Both inputs yield just the outer diagnostic `1..10`. Recovery pops the earlier object and its diagnostic. The outer action sees the same surviving children and spans in each case. [Tests](../example/json/src/main.rs) also check that independent objects which survive recovery retain their individual diagnostics.

## Observations to preserve

| Boundary | Preserve | Freedom within the boundary |
| --- | --- | --- |
| Recognition | First matching token declaration, accepted inputs, recovery vs ordinary success, precedence, `%dprec`, greedy and lazy choices. | State numbering, table layout, internal shifts and representation of generated patterns. |
| Semantic results | Each reachable result, including duplicates and the order of items in lists and tuples. | Skip unused construction only if no rejection, observable state change or other dependency can be lost. External logging and call counts alone do not constrain that choice. |
| Action rejection | `Err` and `?` reject that path even under `!`. Preserve pending siblings, their original values and the observable order of dependent actions. | Avoid exploring impossible alternatives. Do not introduce speculative user actions on new paths. A callback that merely appears to produce a value can reject via a macro. Treat opaque code conservatively. |
| Incremental calls | Restore saved semantic values on backtracking and preserve the observable queries. | Replay and stack representation may change. |
| Failure and recovery | An actual failure with its own token, logical index, span, reason, and recovery from `NoAction` with the correct unwound span. Respect invalidation and reset. | State IDs and rendering can change. Batch preview may change which failures are reported. Compare like schedules first. |
| Enumeration | For one generated parser, batch and incremental input agree on successful enumeration, including the first result. Keep all successes including equal values. Dropping the iterator skips unexplored work. | Across builds the order of unranked ties is free. Checkpoint counts, read-ahead and buffer sizes are internal. |
| Merging | Same nonterminal, token interval and shared prefix. Merge inner groups first. Fold each candidate with its value before continuing. Preserve the merged position and never retry its members. Keep all packed trees when enabled. | No fixed fold order or physical call count. A non-associative or non-commutative fold can select different results, affecting even a later rejection. |
| Spans | Child order and equivalent positions wherever observed. A unit production forwards its child. Infer empty positions from the preceding end. Preserve explicit EOF and the interval consumed by recovery. | Reuse equivalent spans and regroup associative joins. Ignore empty derivations when covering real tokens. A zero-width shifted token still contributes. |
| Trees | Preserve token order, user-visible nodes and all packed alternatives of a merge. | Generated grouping and the time at which stack snapshots show it can change. |
| Queries | [CFG simulation](../rusty_lr_core/src/parser/nondeterministic/dfs/query.rs) includes replayable checkpoints and invokes no actions. Keep syntactic expectations distinct from semantic acceptance. | An alternative simulated as viable can later return `Err`. |
| Resources | Memory safety, valid ownership, fallible API behavior and the documented failure state. | No exact clone, drop, allocation or stack counts. Check asymptotic growth separately. Different layouts can exhaust a finite allocator at different points. |

## Empty spans at a merge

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

1. **Ties.** Preserve explicit ranking and the multiset of successful values across optimizations. For a fixed generated parser compare the full order across input splits.
2. **Merges.** Compare the logical participants with multiplicity. Order-independent results require user operations that are associative and commutative on semantic values. A parent can observe a choice of representative if recovery introduces distinct spans.
3. **Failed paths.** Check the reason and source position of each reported failure. No parser has to invent failures for paths it did not visit. The position, membership, order and multiplicity may change. Compare the [expected classes](../SYNTAX.md#reporting-failures) against the reported stacks for each diagnostic separately.
4. **User Rust.** Treat logging, externally shared mutations, panics, divergence and reference-count observations as unsuitable for computing portable parse results. A `Clone` of shared mutable data does not isolate branch edits. The [item lifetime regression](../rusty_lr/tests/integration/optimizations.rs) originated in `b09e29d6` when bounding repetition stack growth. Keep it as a warning about changed retention, without promising a lifetime for every intermediate value.
5. **Generated Rust and diagnostics.** Type-check elided actions with their original binding types. Require embedded macros to expose their grammar dependencies explicitly. Keep declared types and binding semantics. Review changes to generated trait bounds and auto traits such as `Send` and `Sync`. State numbers, conflict reports and warning counts can depend on the optimized grammar, while lint policy must leave parsing unchanged.

### Two observable differences between optimization levels

The examples below used `%tokentype char;` and `%start S;`. They distinguish stable results from properties of the generated representation.

- **Named forwarding nodes.** For `S(char): a=A 'x' { a }; A(char): 'a';`, the generated `NonTerminals` enum includes `A` with `none` and omits it with `balanced`. A tree snapshot cannot show the same named node in both. Decide whether a pure forwarding rule counts as a meaningful node before requiring tree equality.
- **Auto traits.** For `S: Item!; Item(Option<std::rc::Rc<u8>>): 'x' { None };`, a bound `SContext: Send` fails under `none` (E0277) and passes under `balanced`. The elided expression still type-checks. Its type disappears from the stored stack. Requiring identical auto traits would constrain storage optimizations even when no value is ever used.

## Implications for validation

Compare ordered transitions and terminal classes after the grammar is fixed. Check action demand before discarding values. A row correspondence alone cannot justify a changed production or prove a Rust callback pure. Check user-visible tree nodes, termination and resource growth separately from the LR table. A valid identity map can also hide a disabled pass. Keep a small progress witness per optimization and negative tests that corrupt evidence.

The [grammar differential harness](../scripts/grammar-diff/README.md) already compares ordered outcomes across layouts and optimization levels. Keep that stronger signal to detect unexpected changes. A change in unranked tie order alone can still meet the contract. Use execution tests for generated Rust, merge spans, checkpoint edits, error reporting and allocator behavior that static checks do not cover.
