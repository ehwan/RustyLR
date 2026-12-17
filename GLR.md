# Lazy-Backtracking GLR Parsing in RustyLR

RustyLR supports **Lazy-Backtracking GLR** parsing, enabling it to process ambiguous or context-sensitive grammars that traditional deterministic LR(1) or LALR(1) parsers cannot handle.

When a GLR parser encounters a conflict (such as a shift/reduce or reduce/reduce conflict), it does not fail. By default, RustyLR's GLR context (`<Start>Context`, an alias of `<Start>DfsContext`) uses **lazy depth-first backtracking**: it advances **one active branch** at a time, records choice points as lazy checkpoints only when conflicts actually occur, and automatically backtracks and replays buffered tokens if the active branch fails on a later token.

![Lazy-Backtracking GLR Parsing](images/glr_dfs.svg)

---

## Default conflict handling

Conflicts are nonfatal by default. You can [reject conflicts during generation](SYNTAX.md#diagnostic-suppression). However, you should still be mindful of conflict points in your grammar, as long ambiguous spans increase checkpointing and potential backtracking replay work at runtime.

> [!TIP]
> The `rustylr` CLI reports GLR conflicts by default, distinguishing ambiguous parses (showing the earlier and later action in each DFS pair) from examples where later input helps distinguish branches (pass `-c` / `--no-conflict` to hide conflict notes, or `-b` / `--no-backtrace` to omit LR(0) backtraces).

![GLR Conflict Diagnostics](images/glr_diagnostics.svg)

---

## Reading conflict diagnostics

A **lookahead bound** is an upper limit on the number of input tokens needed to distinguish two competing actions. It includes the current token. RustyLR reports a bound for one action pair on one terminal in one state.

Consider this grammar.

```
%tokentype char;
%start S;
S: A ',' ':' ';' | B ',' ':' '.';
A: 'x' 'y';
B: 'x' 'y';
```

After `xy`, the comma permits either reduction. DFS tries `A` before `B`. Both branches can shift the colon. A semicolon keeps the first branch viable. A period forces DFS to try the second branch. Here the diagnostic reports **`k <= 3`**, counting the comma, the colon and the distinguishing terminal.

The bound covers the displayed pair of actions on this terminal in one state before table compression, across all incoming stacks. State numbers can change during compression. The example shows one stack and a sample of its continuations. Other stacks can require different tokens. The bound does not establish a minimum, classify the whole grammar as LR(k), or predict checkpoint lifetime. The analysis considers syntactic actions before semantic rejection and panic-mode recovery. It leaves the generated parser and DFS exploration order unchanged.

The generator first explores common prefixes up to 64 terminals. For unresolved pairs it can also check which stacks have a successful continuation to end of input after precedence resolution. A branch that can shift a token but can never finish does not count as a successful continuation. This second check can prove a bound even when the distinguishing state lies deep in the shared stack.

Consider a recursive conflict.

```
%tokentype char;
%start S;
S: A 'x' | B 'y';
A: 'a' A 'b' | 'p';
B: 'a' B 'b' | 'p';
```

After reading `aaap`, the parser can reduce `p` to either `A` or `B` on the first `b`. Both choices allow three copies of `b`. One can finish with `x`, the other with `y`. Each additional `a` before `p` permits one more shared `b`. The diagnostic reports **no fixed lookahead** because no single token count works across all such entries. The notation `('a')^n` repeats the marked input before the conflict, with `n >= 1`. A pattern like `'b' ('b')…` describes arbitrarily long common prefixes starting at the conflict. Each branch has a successful extension, and the two extensions may differ. This result alone does not establish ambiguity.

A repeated state alone is insufficient evidence. The generator checks a reachable common entry, repeatable stack operations and accepting continuations. If neither proof succeeds, **The analysis could not determine a lookahead bound** explains where the initial prefix search stopped. A later successful proof replaces that reason. The diagnostic reports one reason for the displayed pair, omitting the internal limits of individual follow-up searches.

For example, suppose both branches read 64 copies of `'b'` before one expects `'x'` and the other expects `'y'`. The prefix search reaches its 64-token limit. Here the 65th token would distinguish the branches. DFS can keep parsing beyond the analysis limit.

| Reason shown for an unknown result | How to interpret it |
| --- | --- |
| Token limit | Check whether the alternatives share a long sequence before their first difference. |
| Parser stack limit | A decision can depend on earlier input or nested rules. The example shows just one path to the conflict. |
| Work limit for this pair | The search stopped before it could check all combinations of the two branches. |
| Work limit shared by the table | Earlier conflicts can use up this budget. A smaller grammar can help isolate the pair. |
| End of input | Both branches have a possible action at EOF. Look for two complete parses of the same input. |
| Parser-only token | The search cannot use a special token such as `error` as ordinary input. |
| Incomplete stack history | The search could not check all incoming stacks. Inspect the rules leading to the conflict. |

An unknown result alone establishes neither ambiguity nor unbounded lookahead. The ambiguity search checks two derivations by replaying them on the same input after precedence and priority resolution. Before reporting a warning, it checks that the merged stack has an accepting continuation. A shared nonterminal alone is insufficient. In [precedence](example/diagnostics/precedence.rustylr), for instance, the reductions before `T` require different tokens. The check is bounded and can miss an ambiguity if a representative expansion fails.

The numbered actions under **Current exploration order** compare a single pair. For ordinary unresolved conflicts, this order can change across versions or optimization settings. Use explicit precedence or greedy and lazy quantifiers to express a preference. In [three](example/diagnostics/three.rustylr), A, B and C all accept `pqb`. B precedes C in the third comparison, while DFS returns A.

### Conflicts introduced by LALR state merging

In the [LALR example](example/diagnostics/lalr.rustylr), the default table preserves the context before `c`. On the next token `d`, it reduces `c` to A after `a` and to B after `b`. With `%lalr;`, the parser reaches the same state in both contexts. Both reductions become available on `d` and on `e`.

RustyLR checks the actions in the original LR(1) states before merging. When the merge alone introduces a conflict, the diagnostic suggests removing `%lalr;` and skips the lookahead search for that cell. A group can also include conflicts that were already present. In that case the diagnostic identifies the mixed origin and retains examples for the original conflicts.

### Conflict severity and suppression

The generator checks up to 32 action pairs per group and displays up to three examples. An ambiguity found later takes priority over a lookahead example. If the search leaves unchecked pairs or cannot produce a representative example, the group gets at least a note. A greedy or lazy quantifier determines DFS order but does not silence a conflict.

| Evidence in the group | CLI | Editor | Build summary |
| --- | --- | --- | --- |
| Two parses for the same input | Warning | Warning | Warning |
| LALR merge, no fixed lookahead, unknown or incomplete pair search | Note | Information | Note |
| Complete pair search with only finite bounds | Help | Hint | Hint |

By default, `lr1!` and Cargo build scripts count the visible groups once per grammar and show the first group at the highest severity. The suggestion targets the conflict kind and terminal. All cells matching the same directive are hidden. Other terminals in the same group keep their own examples and severity. For example, suppressing the ambiguity on `'c'` in [targets](example/diagnostics/targets.rustylr) leaves a hint on `'b'`. [Diagnostic suppression](SYNTAX.md#diagnostic-suppression) applies before counting and leaves parsing unchanged.

- **Macros** — `lr1_with_diagnostics!` reports each visible group separately. Both macros report confirmed ambiguity through Rust’s `deprecated` lint. Denying that lint or all warnings turns it into an error. Notes and hints go to standard error during macro expansion and do not trigger lints.
- **Build scripts** — Cargo prefixes build script messages with `warning:` even for a RustyLR `[note]` or `[hint]`. Read the bracketed level. Set `.cargo_conflict_warnings(true)` for individual groups, `.cargo_conflict_warnings(false)` for ordinary build script output, or `.note_conflicts(false)` to disable GLR conflict reports. Use `.analyze()?` in place of `.build(&output)` to skip code generation.
- **CLI** — `rustylr --analyze src/grammar.rustylr` checks the grammar without generating Rust. Combine it with `--state 0` to inspect a generated state. Normal generation prints diagnostics too.
- **Editors** — the language server includes detailed examples and offers suppression quick fixes.

The [diagnostic examples](example/diagnostics/README.md) exercise all four interfaces with the same source files. A group marked `sampled pairs` lists distinct results for selected cases. The CLI and language server identify the corresponding actions.

## How Lazy-Backtracking GLR Works

`<Start>Context` is generated as an alias of `<Start>DfsContext` (`rusty_lr::parser::nondeterministic::DfsContext`, defined in `rusty_lr::parser::nondeterministic::dfs::Context`):

- **Single active branch with lazy checkpoints:** When a lookahead encounters multiple valid CFG actions (shift/reduce or reduce/reduce), the parser pins the shared stack node, saves a checkpoint with cloned `UserData`, and proceeds along the first alternative.
- **Zero-clone deterministic spans:** Input tokens are buffered only while at least one checkpoint is live. On deterministic spans with no live checkpoints—or once backtracking pops the last alternative of the final checkpoint—stack segments, `UserData`, and input tokens are mutated or moved in place with **zero token buffering and zero cloning**, approaching deterministic parser performance.
- **Automatic backtracking & replay:** If the active branch fails on a later token, the context automatically backtracks to the most recent checkpoint and replays buffered tokens until a valid branch succeeds (trade-off: failing after a long ambiguous span requires replaying buffered tokens since that checkpoint).
- **Valueless repetitions** can use constant parser stack space for the list itself. For example, given `Item: '(' 'a' ')';`, the generator can reduce each completed item into the list in `Item+`, `Item*`, or `$sep(Item, ',', +)`. The generated list rules must be action-free. An item may run a reduce action, but it must consume input and leave no stored semantic value. Discarding a typed item with `Item!+` can still leave a value on the stack if another production uses it. In that case RustyLR keeps right recursion so the value lives until the same reduction as before.
  - The rewrite covers a single terminal or nonterminal with at most one terminal separator. It checks the original and trial LR tables for conflicting states and precedence decisions involving the repetition. If a candidate fails, RustyLR restores that helper and rechecks the remaining candidates once. If that check fails, it restores the whole batch. Unrelated conflicts can still create DFS checkpoints before the repetition.
  - Intermediate states where recovery can shift or reduce on `error` must remain reachable. For example, in `S: Item+ ';' | Item error ';';` the first `Item` must remain available when unwinding from `(a)(a)x;`. An `error` alternative at the entry to the whole run can still recover by popping that run.
  - Default locations and explicit `std::ops::Range<T>` or `core::ops::Range<T>` with primitive integer bounds permit regrouping. Other location spellings, including aliases, keep the original merge order. `%nooptim;` disables the rewrite.
- **Nonterminal list reductions** can reuse the item just produced by a successful action. When the DFS plan selects an item reduction immediately followed by a generated list reduction, the parser can initialize or extend the list directly. This also works for lists that collect values. If a checkpoint separates the item from its list or separator, the parser runs the ordinary reduction. The parsing tables, lookahead checks and branch order stay the same.
- **Folded terminal shifts** can also build a vector in input order or wrap a present optional terminal in `Some` when the generated helper passes the same checks. A separated list consumes the separator on append. The vector still uses space proportional to the number of items. With `tree` enabled, the tree still stores every terminal, and its internal nesting can change.
- **Exploration order (`ShiftReduceOrder`):** The current implementation normally tries reductions in rule order before shifting. Greedy quantifiers (`*`, `+`, `?`, `$sep(..., *)`, `$sep(..., +)`) prefer shift-first while lazy quantifiers (`*?`, `+?`, `??`, `$sep(..., *?)`, `$sep(..., +?)`) prefer reduce-first. When multiple reductions coexist with a shift on the same `(state, terminal)`, any explicit reduce-first rule conservatively takes precedence over shift-first.

---

## Example: Ambiguous Expression Grammar

Below is a simple grammar illustrating shift/reduce conflicts caused by operator ambiguity:

```rust
%tokentype char;
%start E;

Digit(char) : ch=['0'-'9'] { ch };

E(i32)
    : E '+' e2=E   { E + e2 } // Shift/Reduce conflict: + vs + or *
    | E '*' e2=E   { E * e2 } // Shift/Reduce conflict: * vs + or *
    | Digit     { Digit.to_digit(10).unwrap() as i32 }
    ;
```

For the input string `1 + 2 * 3 + 4`, this grammar admits multiple valid parse trees due to the absence of operator precedence and associativity:
- `((1 + 2) * 3) + 4`
- `(1 + (2 * 3)) + 4`
- `1 + ((2 * 3) + 4)`
- `1 + (2 * (3 + 4))`
- `(1 + 2) * (3 + 4)`

`<Start>Context` explores branches in depth-first order and returns the first valid parse tree from `accept()`, backtracking automatically whenever a chosen branch fails later in the input.

---

## Advanced Dynamic Ambiguity Resolution

RustyLR allows you to resolve grammar conflicts and prune parsing branches dynamically within your reduce actions. This is an advanced GLR escape hatch; for ordinary operator precedence, prefer `%left`, `%right`, `%precedence`, and `%prec`. The reserved `error` terminal can participate in precedence declarations when recovery productions need deterministic conflict resolution.

### Rejecting a branch with `Err`

A reduce action can reject the current interpretation based on `lookahead` or branch-local data. Other alternatives remain available. For example, the following grammar rejects a declaration when its first token does not denote a type.

```rust
%tokentype char;
%userdata bool;
%error &'static str;
%start S;

S(&'static str)
    : Declaration { "declaration" }
    | 'T' '*' 'x' { "expression" }
    ;
Declaration(())
    : 'T' '*' 'x' { if !*data { return Err("T is not a type"); } }
    ;
```

With `false` as user data, only the expression succeeds. With `true`, both interpretations can succeed. The generator analyzes the grammar without executing Rust actions, so it can still report ambiguity.

---

## Parsing with the GLR Parser

Initialize the generated `<Start>Context` with initial user data (or `with_default_userdata()` when the user data type implements `Default`), and feed your terminal symbols (tokens) to it using `feed` (basic) or `feed_location` (location-aware). Both return `Result<(), ParseError>`.

User data is branch-local. When the parser creates a checkpoint at a conflict, `UserData` is cloned so each branch owns and mutates its own `UserData` value independently. Token values, semantic return values, and user data must therefore implement `Clone` for GLR parsing.

`NoAction` is the only feed failure that means the CFG cannot consume the lookahead terminal. `ReduceAction` means the terminal was grammatically feedable, but a runtime semantic action failed. Panic-mode recovery (`error` token) is entered lazily only when every branch reaching the failing token fails with `NoAction`.

When every branch reaching a token fails, `ParseError::branch_errors` reports each branch's failure as a `ParseErrorBranch` (`NoAction { state, userdata }` or `ReduceAction { state, source, userdata }`):

- A branch that fails with `NoAction` has not mutated its stack or user data for the lookahead. When no branch succeeds, `NoAction` branches are restored into the context so it remains reusable for subsequent calls.
- A branch that fails with `ReduceAction` may have partially mutated semantic state; that branch is consumed, and its user data is moved into `ParseErrorBranch::ReduceAction`.
- If no branch succeeds and no reusable `NoAction` branch remains, the context itself is consumed, and later `feed()` or `accept()` calls return a consumed-context error.
- Successful `accept()` moves the first valid `(parse_result, userdata)` pair out and consumes the context.

```rust
// Include the generated parser module
mod parser;

fn main() {
    let mut context = parser::EContext::with_default_userdata();

    let input = vec!['1', '+', '2', '*', '3', '+', '4'];

    // Feed tokens to the GLR parser
    for token in input {
        // basic feeding:
        if let Err(e) = context.feed(token) {
            eprintln!("Fatal parse error: {}", e);
            return;
        }

        // or location-aware feeding (if %location is configured in the grammar):
        // let span = MySpan { start: ..., end: ... };
        // if let Err(e) = context.feed_location(token, span) {
        //     eprintln!("Fatal parse error: {}", e);
        //     return;
        // }
    }

    // Optionally reject the current branch mid-parse and backtrack to the next valid branch:
    // if let Some(discarded_userdata) = context.discard_branch() { ... }

    // Retrieve the first valid parse tree result
    match context.accept() {
        Ok((result, userdata)) => {
            println!("Parse tree result: {:?}, userdata: {:?}", result, userdata);
        }
        Err(e) => {
            eprintln!("Parsing failed: {}", e);
        }
    }
}
```

### Key API Components
- **`EContext::new(userdata)`**: Initializes a new depth-first GLR context with initial user data (`EContext` is an alias of `EDfsContext`). Use `EContext::with_default_userdata()` when `UserData: Default`.
- **`context.feed(token)` / `context.feed_location(token, location)`**: Feeds a token (optionally with its location span) into the active branch, backtracking automatically on failure, and returns `Result<(), ParseError>`.
- **`context.discard_branch()`**: Explicitly discards the current active branch, returns its `UserData` as `Option<UserData>`, and advances to the next valid branch at the current input position (returns `None` once the context is consumed).
- **`context.accept()`**: Finalizes parsing (feeding EOF), returning the first successful `(parse_result, userdata)` pair and consuming the context. `NoAction` branches remain reusable on failure.
- **`context.accept_all()`** returns an iterator over [all successful paths](#enumerating-successful-parses).
- **`ParseError::branch_errors`**: Branch-grouped diagnostics for all branches that reached the failing token. Each `ParseErrorBranch` is either `NoAction { state, userdata }` or `ReduceAction { state, source, userdata }`.

> [!NOTE]
> `can_feed(&self, term)`, `can_accept(&self)`, `can_panic(&self)`, and `expected_token(&self)` inspect the active branch first and then simulate unvisited checkpoints across buffered tokens using **pure CFG transitions** (without replaying `reduce_action`s). For pure-CFG grammars this is exact; for grammars using semantic pruning (`Err`), an unvisited checkpoint that would fail semantically on an earlier buffered token has not been replayed yet and may temporarily still contribute to `can_feed` / `can_accept` / `can_panic` / `expected_token` until replay occurs during `feed()`/`accept()`.

---

## Enumerating successful parses

Call `accept_all()` to get one `(start_value, userdata)` pair per successful path, including distinct paths that return identical values. The parser tries EOF immediately, so it can find alternatives that first appear at EOF. If every path fails, you get the same error and retry behavior as `accept()`.

On success, the context is consumed. The iterator owns the first result and any remaining checkpoints and buffered input. Its first result matches `accept()` on the same parser state. Requesting more results resumes depth-first search, replays tokens and runs reduce actions. An action that returns `Err` rejects just that path. Dropping the iterator skips unvisited paths and frees their saved state. Use `.take(n)` to limit how many successes you consume. Finding even one more success can require exploring many failed paths.

Changes through `userdata_mut()` or `userdata_all_mut()` affect only the active branch. Other branches resume with the user data saved at their checkpoints. Put updates that need to run during replay in reduce actions. Shared objects such as `Rc<Cell<_>>` and external side effects are shared across attempts.

```rust
use rusty_lr::lr1;

lr1! {
    %tokentype char;
    %userdata Vec<&'static str>;
    %start S;

    S(i32): A;
    A(i32): 'a' {
        data.push("left");
        1
    }
    | 'a' {
        data.push("right");
        2
    };
}

let mut context = SContext::new(Vec::new());
context.feed('a').unwrap();

let mut results = context.accept_all().unwrap().collect::<Vec<_>>();
results.sort_by_key(|(value, _)| *value);

assert_eq!(results, vec![
    (1, vec!["left"]),
    (2, vec!["right"]),
]);
```
