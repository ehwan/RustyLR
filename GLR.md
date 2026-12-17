# Lazy-Backtracking GLR Parsing in RustyLR

RustyLR supports **Lazy-Backtracking GLR** parsing, enabling it to process ambiguous or context-sensitive grammars that traditional deterministic LR(1) or LALR(1) parsers cannot handle.

When a GLR parser encounters a conflict (such as a shift/reduce or reduce/reduce conflict), it does not fail. By default, RustyLR's GLR context (`<Start>Context`, an alias of `<Start>DfsContext`) uses **lazy depth-first backtracking**: it advances **one active branch** at a time, records choice points as lazy checkpoints only when conflicts actually occur, and automatically backtracks and replays buffered tokens if the active branch fails on a later token.

![Lazy-Backtracking GLR Parsing](images/glr_dfs.svg)

---

## Enabling GLR Parsing

To generate a GLR parser in RustyLR, add the `%glr;` directive to your grammar definition. This directive instructs the parser generator to construct a non-deterministic parsing table and runtime context capable of exploring alternative parse branches.

Once the `%glr;` directive is active, grammar conflicts will not be reported as compiler errors. However, you should still be mindful of conflict points in your grammar, as long ambiguous spans increase checkpointing and potential backtracking replay work at runtime.

> [!TIP]
> The `rustylr` CLI reports GLR conflicts by default, distinguishing ambiguous parses (showing the earlier and later action in each DFS pair) from examples where later input helps distinguish branches (pass `-c` / `--no-conflict` to hide conflict notes, or `-b` / `--no-backtrace` to omit LR(0) backtraces).

![GLR Conflict Diagnostics](images/glr_diagnostics.svg)

---

## Reading conflict diagnostics

Consider this grammar.

```
%glr;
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
%glr;
%tokentype char;
%start S;
S: A 'x' | B 'y';
A: 'a' A 'b' | 'p';
B: 'a' B 'b' | 'p';
```

After reading `aaap`, the parser can reduce `p` to either `A` or `B` on the first `b`. Both choices allow three copies of `b`. One can finish with `x`, the other with `y`. Each additional `a` before `p` permits one more shared `b`. The diagnostic reports **no fixed lookahead** because no single token count works across all such entries. The notation `('a')^n` repeats the marked input before the conflict, with `n >= 1`. A pattern like `'b' ('b')…` describes arbitrarily long common prefixes starting at the conflict. Each branch has a successful extension, and the two extensions may differ. This result alone does not establish ambiguity.

A repeated state alone is insufficient evidence. The generator checks a reachable common entry, repeatable stack operations and accepting continuations. If neither proof succeeds, **Lookahead: unknown** explains where the initial prefix search stopped. A later successful proof replaces that reason. The diagnostic reports one reason for the displayed pair, omitting the internal limits of individual follow-up searches.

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

The labels `DFS earlier` and `DFS later` compare two actions. In [three](example/diagnostics/three.rustylr), A, B and C all accept `pqb`. B precedes C in the third comparison, while DFS returns A.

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

When `%glr;` is enabled, `<Start>Context` is generated as an alias of `<Start>DfsContext` (`rusty_lr::parser::nondeterministic::DfsContext`, defined in `rusty_lr::parser::nondeterministic::dfs::Context`):

- **Single active branch with lazy checkpoints:** When a lookahead encounters multiple valid CFG actions (shift/reduce or reduce/reduce), the parser pins the shared stack node, saves a checkpoint with cloned `UserData`, and proceeds along the first alternative.
- **Zero-clone deterministic spans:** Input tokens are buffered only while at least one checkpoint is live. On deterministic spans with no live checkpoints—or once backtracking pops the last alternative of the final checkpoint—stack segments, `UserData`, and input tokens are mutated or moved in place with **zero token buffering and zero cloning**, approaching deterministic parser performance.
- **Automatic backtracking & replay:** If the active branch fails on a later token, the context automatically backtracks to the most recent checkpoint and replays buffered tokens until a valid branch succeeds (trade-off: failing after a long ambiguous span requires replaying buffered tokens since that checkpoint).
- **Valueless terminal repetitions** use constant parser stack space for eligible runs such as `item+!` and `item*!`. The generator excludes a repetition if one of its productions occurs in an LR state with competing actions or participates in a conflict resolved by precedence. It repeats this check after changing to left recursion. If the change introduces a conflict, it restores the affected helpers and rechecks the remaining candidates once. If that check fails, the entire batch keeps its original right recursion. Unrelated conflicts can still create DFS checkpoints or shared BFS prefixes before a folded run. The rewrite preserves intermediate states where recovery can shift or reduce on `error`. For example, in `S: 'a'!+ ';' | 'a' error ';';` the first `'a'` must remain available when unwinding from `aax;`. An `error` alternative at the entry to the whole run can still recover by popping that run. The generator accepts default locations and explicit `std::ops::Range<T>` or `core::ops::Range<T>` with primitive integer bounds. Such ranges keep the first start and last end. Other location spellings, including aliases, retain the original merge order. `%nooptim;` disables the rewrite. It covers generated action-free repetitions of one terminal, including lists with a single terminal separator.
- **Folded terminal shifts** can also build a vector in input order or wrap a present optional terminal in `Some` when the generated helper passes the same checks. A separated list consumes the separator on append. The vector still uses space proportional to the number of items. With `tree` enabled, the tree still stores every terminal, and its internal nesting can change.
- **Exploration order (`ShiftReduceOrder`):** By default, reductions run before shifting (in rule order), preserving `*shift = false` semantics. Greedy quantifiers (`*`, `+`, `?`, `$sep(..., *)`, `$sep(..., +)`) prefer shift-first while lazy quantifiers (`*?`, `+?`, `??`, `$sep(..., *?)`, `$sep(..., +?)`) prefer reduce-first. When multiple reductions coexist with a shift on the same `(state, terminal)`, any explicit reduce-first rule conservatively takes precedence over shift-first.

---

## Example: Ambiguous Expression Grammar

Below is a simple grammar illustrating shift/reduce conflicts caused by operator ambiguity:

```rust
%glr;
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

### 1. Pruning Paths via `Err`
If a reduce action evaluates to a semantic error and returns `Err`, the parser immediately discards that active branch and backtracks to the next checkpoint. By checking the lookahead token or parsing context, you can selectively fail unwanted paths.

### 2. Disabling Shift Actions (`*shift = false;`)
You can control lookahead behavior directly by modifying the mutable `shift` flag (exposed in reduce actions as `shift: &mut bool`). Setting `*shift = false;` instructs the parser not to perform a pending shift action on the current lookahead token, effectively forcing a reduction and pruning the shift alternative (note: `*shift = false` only suppresses a pending shift when reductions run before shifting, i.e., `ReduceFirst`).

### Example: Enforcing Precedence via Actions
Keep the `Digit` production from the [expression grammar](#example-ambiguous-expression-grammar) and replace its `E` productions with the following. The `%error` directive sets the error type returned by the addition action.

```rust
%error String;

E(i32)
    : E '+' e2=E {
        match lookahead.to_term() {
            Some('*') => {
                // If the next token is '*', return an error to prevent reducing
                // this addition first. This prunes the '+' reduction branch and
                // allows '*' to shift first (multiplying 2 * 3 before adding 1).
                return Err("defer addition for multiplication".to_string());
            }
            _ => {
                // Otherwise, prevent shifting further tokens and force the reduction
                *shift = false;
                E + e2
            }
        }
    }
    | E '*' e2=E {
        // Enforce left-associative reduction for multiplication
        *shift = false;
        E * e2
    }
    | Digit { Digit.to_digit(10).unwrap() as i32 }
    ;
```

### Predefined Variables in Reduce Actions
- **`lookahead`**: A reference of type `&TerminalSymbol<TokenType>` pointing to the next token in the input stream (either a user-supplied terminal or a special symbol like `error`).
- **`shift`**: A mutable reference of type `&mut bool` that controls whether the parser is allowed to shift the next token.

---

## Parsing with the GLR Parser

Initialize the generated `<Start>Context` with initial user data (or `with_default_userdata()` when the user data type implements `Default`), and feed your terminal symbols (tokens) to it using `feed` (basic) or `feed_location` (location-aware). Both return `Result<(), ParseError>`, matching the deterministic parser interface.

In GLR mode, user data is branch-local. When the parser creates a checkpoint at a conflict, `UserData` is cloned so each branch owns and mutates its own `UserData` value independently. Token values, semantic return values, and user data must therefore implement `Clone` for GLR parsing.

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
- **`ParseError::branch_errors`**: Branch-grouped diagnostics for all branches that reached the failing token. Each `ParseErrorBranch` is either `NoAction { state, userdata }` or `ReduceAction { state, source, userdata }`.

> [!NOTE]
> `can_feed(&self, term)`, `can_accept(&self)`, `can_panic(&self)`, and `expected_token(&self)` inspect the active branch first and then simulate unvisited checkpoints across buffered tokens using **pure CFG transitions** (without replaying `reduce_action`s). For pure-CFG grammars this is exact; for grammars using semantic pruning (`Err` or `*shift = false`), an unvisited checkpoint that would fail semantically on an earlier buffered token has not been replayed yet and may temporarily still contribute to `can_feed` / `can_accept` / `can_panic` / `expected_token` until replay occurs during `feed()`/`accept()`.

---

## Optional: Breadth-First GLR (`<Start>BfsContext`)

<details>
<summary>Click to expand Breadth-First GLR (<code>&lt;Start&gt;BfsContext</code>) details and example</summary>

If you need **all** ambiguous parse trees at once, simultaneous inspection of every active branch, or per-feed diagnostics for pruned sibling branches, `%glr;` also generates an optional breadth-first context **`<Start>BfsContext`** (`rusty_lr::parser::nondeterministic::BfsContext`) sharing the exact same `Parser` and `ParserTables`.

![GLR Parsing with Shared-Prefix Branching](images/glr_branching.svg)

Unlike the default Lazy-Backtracking `<Start>Context`, `<Start>BfsContext` forks and advances every active branch together on each token:
- `feed()` / `feed_location()` return `Result<FeedSuccess<...>, ParseError<...>>`, where `FeedSuccess::errors` reports any sibling branches pruned while at least one branch survived.
- `accept_all()` returns an iterator over `(parse_result, userdata)` for every surviving parse tree (in addition to `accept()`).
- Provides multi-branch inspection helpers such as `len_paths()`, `state_stacks()`, `states()`, `userdata_all()`, and `to_tree_lists()` (with the `tree` feature).

```rust
use rusty_lr::lr1;

lr1! {
    %glr;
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

let mut context = SBfsContext::new(Vec::new());
let success = context.feed('a').unwrap();
assert!(success.errors.is_none());

let mut results = context.accept_all().unwrap().collect::<Vec<_>>();
results.sort_by_key(|(value, _)| *value);

assert_eq!(results, vec![
    (1, vec!["left"]),
    (2, vec!["right"]),
]);
```

</details>
