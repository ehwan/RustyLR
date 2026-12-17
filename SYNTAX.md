# Syntax

This document provides a comprehensive guide to the grammar definition syntax used by RustyLR. The syntax is heavily inspired by parser generators like *Yacc* and *Bison*, but tailored to integrate seamlessly with the Rust programming language.

---

## Quick Reference

- [Token Type (`%tokentype`)](#token-type-must-defined)
- [Token Definition (`%token`)](#token-definition-must-defined)
- [Production Rules](#production-rules)
- [Patterns](#patterns)
- [ProductionType (Non-Terminal Types)](#productiontype-optional)
- [Reduce Actions](#reduceaction-optional)
- [Accessing Data in Reduce Actions](#accessing-token-data-in-reduceaction)
- [Exclamation Mark (`!`) Value Discard](#exclamation-mark-)
- [Start Symbol (`%start`)](#start-symbol-must-defined)
- [Userdata Type (`%userdata`)](#userdata-type-optional)
- [Conflict Resolution](#resolving-conflicts)
  - [Panic-Mode Error Recovery (`error`)](#panic-mode-error-recovery)
  - [Operator Precedence (`%left`, `%right`, `%precedence`, `%prec`)](#operator-precedence)
- [Error Type (`%error`)](#error-type-optional)
- [Disabling Table Optimization (`%nooptim`)](#no-optimization)
- [Location Tracking (`%location`)](#location-tracking)
- [Diagnostic Suppression (`%allow`)](#diagnostic-suppression)
- [Variable Substitution](#variable-substitution)
- [Advanced Parser Controls](#advanced-parser-controls)
  - [Memory Optimization with `box`](#memory-optimization-with-box)
  - [Custom Token Ranges](#custom-token-ranges)

  - [GLR Parser Generation (`%glr`)](#glr-parser-generation)
  - [Advanced GLR Reduce Controls](#advanced-glr-reduce-controls)
  - [Rule Priority (`%dprec`)](#rule-priority)
  - [LALR(1) Parser Generation (`%lalr`)](#lalr-parser-generation)

---

## Overview

A standalone `.rustylr` file starts with optional Rust items such as imports and token definitions. A line containing `%%` separates those items from the grammar. Keep the delimiter even when the Rust section is empty.

- **CLI** — Run `rustylr src/grammar.rustylr src/parser.rs` to generate a Rust module from a file.
- **Cargo build script** — Enable the `build` feature on your build dependency and use `rusty_lr::build::Builder` in `build.rs` to process the same file.
- **Procedural macro** — Put only the grammar after `%%` inside `rusty_lr::lr1! { ... }`. Define any Rust items outside the macro.

---

## Token Type (Must Defined)

```
%tokentype <RustType> ;
```

Defines the Rust type representing the input terminal symbols (tokens). The `<RustType>` must be in scope at the place where the parser is generated.

### Example
```rust
#[derive(Debug, Clone)]
pub enum Token {
    Ident(String),
    Num(i32),
    Plus,
    Minus,
}

// In the grammar section:
%tokentype Token;
```

---

## Token Definition (Must Defined)

```
%token name <MatchPattern> ;
```

Use `%token` to give a Rust match pattern a terminal name. For `char` and `u8` input, you can use literals like `'+'` and `b'+'` directly without a `%token` declaration.

### How it works under the hood
Under the hood, RustyLR generates a standard Rust `match` statement where each `<MatchPattern>` is used directly as a match arm pattern to identify the token:

```rust
match terminal_token {
    // The <MatchPattern> you wrote is placed here verbatim:
    <MatchPattern> => { /* Classified as terminal `name` */ },
    ...
}
```

Because of this direct translation, **any pattern that is valid in a Rust `match` arm is valid as a `<MatchPattern>`**. This gives you full control and flexibility without requiring separate adapter functions or external filter layers.

---

### Simple Example: Enum Tokens
If your token type is a simple flat enum:

```rust
%tokentype Token;

// Simple patterns matching enum variants
%token id    Token::Ident(_); // Matches Token::Ident("foo")
%token num   Token::Num(_);   // Matches Token::Num(42)
%token plus  Token::Plus;     // Matches Token::Plus
%token minus Token::Minus;    // Matches Token::Minus

Expr
    : id plus num
    | num minus id
    ;
```

---

### Complex Example: Struct/Wrapped Tokens (Structural Pattern Matching)
If you wrap your tokens inside a metadata struct (for example, to carry location spans, comments, or line numbers), you can perform **structural pattern matching** (destructuring) directly inside the `%token` definitions. 

Simply write the pattern that matches the struct's fields exactly as you would in a Rust `match` arm:

1. **Define the Types in Rust:**
   ```rust
   pub struct WrappedToken {
       pub value: Token,
       pub span: Span,
   }

   pub enum Token {
       Num(i32),
       Plus,
   }
   ```

2. **Define the `%token` patterns in the grammar:**
   ```rust
   %tokentype WrappedToken;

   // Think of how you would write the match arm pattern for WrappedToken.
   // You want to destructure the 'value' field and ignore the rest using `..`.
   %token num  WrappedToken { value: Token::Num(_), .. };
   %token plus WrappedToken { value: Token::Plus, .. };
   ```

Under the hood, this translates directly to:
```rust
match terminal_token {
    WrappedToken { value: Token::Num(_), .. } => TerminalClasses::num,
    WrappedToken { value: Token::Plus, .. } => TerminalClasses::plus,
    _ => ...
}
```

Using this approach:
- The entire `WrappedToken` is pushed onto the parser stack, so it is fully accessible inside your `ReduceAction` blocks (allowing you to read `span` or other metadata).
- Complex matching is achieved purely through native Rust pattern matching, avoiding any runtime overhead or intermediate conversion boilerplate.

### Notes
- **Incomplete Token Space:** You do not need to exhaustively define every single possible enum variant. Any tokens not explicitly matched can still be captured using negation sets (e.g., `[^ plus minus]`).

---

## Production Rules

Production rules define how non-terminal symbols are constructed from sequences of other symbols or pattern groups.

```
NonTerminalName
    : Pattern1 Pattern2 ... PatternN %prec OpName { ReduceAction }
    | Pattern1 Pattern2 ... PatternN { ReduceAction }
    ...
    ;
```

### Components
- **`NonTerminalName`**: The name of the non-terminal being defined.
- **`PatternX`**: A symbol (terminal or non-terminal) or a regex-like pattern (see [Patterns](#patterns)).
- **`ReduceAction`**: An optional block of Rust code executed when the production rule is reduced.
- **`%prec OpName`**: Explicitly assigns the operator precedence of the terminal `OpName` to this rule (see [Operator Precedence](#operator-precedence)).

---

## Patterns

RustyLR supports rich regular expression patterns on the right-hand side of production rules:

- **`.`** : Matches any single terminal symbol.
- **`name`** : Matches the terminal or non-terminal symbol `name`.
- **`[term1 term_start-term_last]`** : Matches any terminal symbol in the specified set.
- **`[^term1 term_start-term_last]`** : Negated set. Matches any terminal symbol *not* in the specified set.
- **`P*`** / **`P*?`** : Matches zero or more repetitions of pattern `P` (binds as a `Vec<P>`). In GLR mode (`<Start>Context`), `P*` is greedy (prefers shifting to consume more) while `P*?` is lazy / non-greedy (prefers reducing to stop earlier).
- **`P+`** / **`P+?`** : Matches one or more repetitions of pattern `P` (binds as a `Vec<P>`). In GLR mode, `P+` is greedy (shift-first) while `P+?` is lazy (reduce-first).
- **`P?`** / **`P??`** : Matches zero or one occurrence of pattern `P` (binds as an `Option<P>`). In GLR mode, `P?` is greedy (prefers matching `Some(P)`) while `P??` is lazy (prefers matching `None`).
- **`$sep(P, P_separator, repetition)`** : Matches repetitions of `P` separated by `P_separator`. The `repetition` argument can be `*`, `+`, `*?`, or `+?` (defaults to `*` when omitted). Binds as a `Vec<P>`.
- **`(P1 P2 | P3)`** : Grouping and alternation. Use explicit parentheses such as `(P*)?` if you want an optional repetition (`Option<Vec<P>>`) rather than a lazy repetition (`P*?`).
- **`'a'` / `b'a'`** : Character/byte literals (only valid if `%tokentype` is `char` or `u8`).
- **`"abcd"` / `b"abcd"`** : String/byte string literals (only valid if `%tokentype` is `char` or `u8`).
- **`P - TerminalSet`** : Matches pattern `P` but excludes any terminal in the `TerminalSet`.

Literal character and byte ranges such as `['0'-'9']` or `[b'0'-b'9']` are resolved by their literal values. Custom token ranges are also supported for advanced grammars; see [Custom Token Ranges](#custom-token-ranges).

---

## ProductionType (Optional)

You can assign a semantic return type to any non-terminal symbol.

```
NonTerminal(RustType) : ... ;
```

- **`RustType`**: The Rust type that this non-terminal evaluates to when reduced.

### Type Inference with `_`
If you do not want to specify types manually, you can use the `_` placeholder. RustyLR infers the type from a production that forwards a single value, either implicitly or through an identity action such as `{ $1 }`. Give an explicit type when every action computes a new value.

```rust
Expr(_): Term;
```

> [!WARNING]
> If a circular dependency exists (e.g., two rules trying to infer their types from one another without a base type), RustyLR will fail with a compilation error.

For large semantic values, RustyLR also supports boxing selected stack variants. See [Memory Optimization with `box`](#memory-optimization-with-box).

---

## ReduceAction (Optional)

A reduce action is Rust code executed when a rule is matched and reduced.

### General Rules
- If the non-terminal has a `ProductionType`, the reduce action block must evaluate to that type.
- If no `ProductionType` is defined and only one symbol in the rule has a value, the reduce action can be omitted (it automatically forwards that value).
- Actions can return a `Result<ProductionType, ErrorType>` to propagate runtime parser errors.

### Named Variables
Assign names to elements on the right-hand side using the `=` syntax to access their values inside the action block:

```rust
Expr(i32)
    : left=Expr '+' right=Term { left + right }
    ;
```

---

## Accessing Token Data in ReduceAction

Within a `ReduceAction` block, you can access values and metadata from the matched symbols:

### 1. Named Bindings
Explicitly bind a pattern to a variable name:
```rust
Expr(i32) : left=Expr '+' right=Term { left + right };
```

### 2. Default Bindings
If a symbol name is a valid identifier, you can reference it directly without an explicit binding:
```rust
Expr(i32) : Expr '+' Term { Expr + Term };
```

For regex repetitions (e.g., `Term*`), referencing the base name `Term` returns a `Vec<Term>`:
```rust
Sum(i32) : Term* { Term.iter().sum() };
```

### 3. Bison-style Positional Variables
You can access values and locations using index numbers corresponding to the position of the symbol on the RHS (1-indexed):
- **`$1`, `$2`, ...**: The semantic value of the 1st, 2nd, etc. symbol.
- **`@1`, `@2`, ...**: The location/span of the 1st, 2nd, etc. symbol.
- **`@$` (or `@0`)**: The location of the entire reduced non-terminal.

```rust
Expr(i32) : Expr '+' Expr { $1 + $3 };
```

### 4. User Data (`data`)
Access mutable user data owned by the parsing context. It is exposed in reduce actions as `data` (of type `&mut UserData`):
```rust
Expr(i32) : Term { 
    *data += 1; // Increment a parse counter
    Term 
};
```

In GLR mode, user data is branch-local: when the parser forks, the current user data is cloned, and each branch receives its own independently mutable `UserData` value.

GLR parsers also expose advanced reduce-action controls for inspecting lookahead and rejecting the current branch. See [Advanced GLR Reduce Controls](#advanced-glr-reduce-controls).

### Variable Types for Patterns
When matching regex patterns, the bindings yield the following Rust types:
- **`P*`** / **`P*?`** : `Vec<P>`
- **`P+`** / **`P+?`** : `Vec<P>`
- **`P?`** / **`P??`** : `Option<P>`
- **`$sep(P, Sep, Rep)`** : `Vec<P>`

### Greedy vs. Lazy Quantifiers in DFS GLR
When `%glr;` is enabled (using the default `<Start>Context` / `<Start>DfsContext`), quantifiers control the **exploration order** at unresolved shift/reduce conflicts without pruning fallback branches:
- **Greedy quantifiers (`P*`, `P+`, `P?`, `$sep(..., *)`, `$sep(..., +)`)** prefer **shift-first**, consuming as much input as possible before backtracking to shorter matches.
- **Lazy (non-greedy) quantifiers (`P*?`, `P+?`, `P??`, `$sep(..., *?)`, `$sep(..., +?)`)** prefer **reduce-first**, finishing the repetition as early as possible before backtracking to longer matches.

For a discarded terminal repetition such as `'a'!+`, `'a'!*`, or `$sep(item!, comma, +)`, the GLR generator can use left recursion and fold reductions into terminal shifts. It checks LR states containing the generated repetition before and after rewriting. A conflicting state blocks the affected helpers and preserves their greedy or lazy exit preferences. Unrelated conflicts and recovery rules can coexist with folded repetitions. Eligible terminal lists that retain values and present optional terminals can also fold their generated reductions into shifts without changing value order. The generator preserves intermediate recovery points and the merge order of custom locations. See [GLR parsing](GLR.md) for the remaining conditions.

In deterministic LR and breadth-first GLR (`<Start>BfsContext`), lazy quantifiers accept the exact same CFG language as their greedy counterparts (deterministic LR still reports unresolved conflicts as compile-time errors, and `<Start>BfsContext::accept_all()` still yields all valid parse trees).

```rust
// In GLR mode, `.*?` stops at the first `"*/"` instead of consuming through a later `"*/"`:
Comment(Vec<char>) : "/*" body=.*? "*/" { body };
```

### Terminal Sets
For terminal sets (like `[plus minus]`), no default variable name is generated. You must assign a variable name to capture the token value:
```rust
Op(Token) : op=[plus minus] { op };
```

### Pattern Groups
For groupings like `(P1 P2 | P3)`:
- If every branch in the group evaluates to the same type `T`, the group yields a value of type `T`. Otherwise, it yields no value.
- The type of a branch is:
  - Empty if no symbol yields a value.
  - `T` if exactly one symbol yields a value.
  - A tuple `(T1, T2, ...)` if multiple symbols yield values.
- Groups have no default variable name. You must explicitly bind them:
  ```rust
  Expr(i32) : val=( Term | '+' Term ) {
      match val {
          // ...
      }
  };
  ```

---

## Exclamation Mark (`!`)

An exclamation mark (`!`) appended immediately after a symbol tells the parser to discard its value. This is useful for omitting unneeded tokens (like punctuation or delimiters) from the default variable scope.

```rust
// Only the middle `Expr` is kept; the parentheses values are discarded
Expr(i32) : '('! Expr ')'! ; 
```

---

## Start Symbol (Must Defined)

```
%start NonTerminalName ;
```

Defines the entry point of the grammar. Each start symbol must be able to derive a finite sequence of tokens, which may be empty. RustyLR automatically creates an augmented rule with an internal start marker, the selected start non-terminal, and `eof`.

RustyLR generates a `<Start>Context` for every start symbol, including grammars with only one `%start`. Each context initializes parsing for its start symbol and returns that start symbol's typed value when parsing is accepted.

Generated contexts implement `Clone` when the generated semantic-value storage and user data satisfy the required `Clone` bounds. Token values and non-terminal production values stored by the parser must implement `Clone` only when cloning contexts or using parser modes that clone runtime branches.

Context state-stack inspection treats the root parser state as implicit. The reported stack begins with the internal start-branch marker for the selected `%start`.

### Multiple Start Symbols

You can define multiple start symbols by writing multiple `%start` directives:

```
%start Expr;
%start Stmt;
```

When multiple start symbols are defined, RustyLR generates an individual context for each start symbol (e.g., `ExprContext` and `StmtContext`).
- Initializing the context (via `ExprContext::new(...)` or `StmtContext::new(...)`) automatically transitions the parser to the correct starting state for that symbol.
- On success, `accept()` returns a pair containing the selected start value and user data. Where available, `accept_all()` returns an iterator over such pairs.

---

## Userdata Type (Optional)

```
%userdata <RustType> ;
```

Pass the initial value to `<Start>Context::new(userdata)`. Reduce actions access the context's state through `data: &mut UserData`. Successful acceptance returns the final user data alongside the start value.

### Example
```rust
struct ParserState {
    errors: Vec<String>,
}

// In the grammar:
%userdata ParserState;

// In your reduce action:
Expr(i32) : Term {
    if Term < 0 {
        data.errors.push("Negative number encountered".to_string());
    }
    Term
};
```

---

## Resolving Conflicts

### Panic-Mode Error Recovery

```rust
Expr: '{' Stmt* '}'
    | '{' error '}' { println!("Recovered from syntax error at: {:?}", @error); }
    ;
```

The reserved terminal `error` is used to implement panic-mode recovery. Recovery is entered only for `NoAction`, which means the CFG cannot consume the lookahead terminal. `ReduceAction` means the terminal was grammatically feedable, but a runtime semantic action failed.

When the parser encounters an unexpected token:
1. **Pop Stack**: The parser pops states off the parser stack until it finds a state that can shift the `error` symbol. If no such state is found, parsing aborts immediately with a `ParseError::NoAction`.
2. **Shift `error`**: The parser shifts the `error` symbol onto the stack. The initial span/location of the `error` token is set to the span of the popped tokens.
3. **Handle Lookahead & Merge**: 
   - The parser checks the current lookahead token (the one that caused the syntax error).
   - If the lookahead token can legally follow `error` in the grammar, it is shifted and recovery succeeds.
   - If the lookahead token cannot follow `error`, its location span is **merged** into the `error` token's span, the token itself is discarded, and the parser returns `Ok(())` (resuming normal execution for subsequent tokens).
   - Any subsequent fed tokens that cannot follow `error` will continue to be discarded and have their locations merged into the `error` token's location span.
4. **Resume/Reduce**: Once a valid token is fed and successfully shifted, normal parsing resumes, and the recovery rule will eventually be reduced.

#### Notes
- The `error` token does not carry a semantic value.
- You can access the entire span of all discarded/merged tokens using the location binder `@error`.
- In GLR mode, the parser will prefer non-error paths and only trigger error recovery if all active branches fail with `NoAction`.
- **Comparison to Bison**: Unlike Bison, which runs a blocking pull-loop internally to discard tokens until it finds a synchronizing token, RustyLR integrates with a push-based model (`feed()`). If a token cannot follow `error`, RustyLR discards it and merges its location span into the `error` token's span, returning control to the caller. This enables reactive parsing and easy diagnostics via `@error` containing the full range of discarded tokens.

### Operator Precedence

```
%left term1 term2 ... ;
%right term3 term4 ... ;
%precedence term5 term6 ... ;
```

Used to resolve shift/reduce conflicts in expressions. The precedence of terminals is defined by the declaration order of the `%left`, `%right`, and `%precedence` directives (lower to higher).

- **`%left`**: Declares left-associative operators (e.g., `a + b + c` parses as `(a + b) + c`).
- **`%right`**: Declares right-associative operators (e.g., `a ^ b ^ c` parses as `a ^ (b ^ c)`).
- **`%precedence`**: Declares precedence without associativity. Banning chained usage of the operator without parentheses.
- The reserved `error` terminal may be listed in precedence declarations to resolve conflicts introduced by panic-mode recovery productions.

When a conflict arises between shifting a terminal and reducing a production rule:
1. The parser compares the precedence of the lookahead terminal to the precedence of the production's *operator*.
2. The rule's operator is the rightmost terminal in the rule that has a precedence assigned.
3. If the lookahead terminal has higher precedence, the parser **shifts**.
4. If the rule operator has higher precedence, the parser **reduces**.
5. If precedences are equal:
   - For `%left`, the parser **reduces**.
   - For `%right`, the parser **shifts**.
   - For `%precedence`, the parser reports a syntax error.

#### Explicit Precedence (`%prec`)
You can override a production's default operator using the `%prec` directive followed by a terminal name:

```rust
%left '+';
%left '*';
%left UnaryMinus;

Expr
    : Expr '+' Expr
    | Expr '*' Expr
    | '-' Expr %prec UnaryMinus // Gives unary minus higher precedence than '*'
    ;
```



## Error Type (Optional)

```
%error <RustType> ;
```

Sets the type of the error in `return Err(custom_error)` inside a reduce action. The default is `rusty_lr::DefaultReduceActionError`. A deterministic parser reports `ParseError::ReduceAction`. In GLR mode the error prunes the failing branch.

A reduce-action error is semantic failure, not a syntax `NoAction`. It does not enter panic-mode error recovery. In deterministic mode, `NoAction` leaves the context unchanged and reusable, while `ReduceAction` moves user data into the error because the reduce action may have partially mutated semantic state; later `feed()` or `accept()` attempts on that context return `ParseError::ConsumedContext`. `accept()` and `accept_all()` mutably borrow the context: `NoAction` leaves it reusable, while success moves the accepted result and user data out and consumes it. In GLR mode, if another branch successfully shifts the same terminal, the feed succeeds. DFS returns `Ok(())`. Only BFS reports pruned sibling errors through `FeedSuccess::errors`. If no branch survives, branches that only saw `NoAction` are restored for reuse and branches that failed with `ReduceAction` are consumed; later `feed()` or `accept()` reports a consumed-context error only if no reusable branch remains. GLR parse errors expose `branch_errors`, where each `ParseErrorBranch` is either `NoAction { state, userdata }` or `ReduceAction { state, source, userdata }` for one nondeterministic branch.

## No Optimization

```
%nooptim;
```

Disables optimization passes on the generated table (such as unit-production elimination, terminal class merging, reduce-only state bypass, pattern reduce-state folding, equivalent-state minimization, and linear terminal-shift chain compression). Use this for debugging or to speed up the parser generation compilation phase itself.



## Location Tracking

```
%location <RustType> ;
```

Enables location tracking in the parser. The specified `<RustType>` must implement the `rusty_lr::Location` trait:

```rust
pub trait Location: Clone {
    fn new<'a>(stack: impl Iterator<Item = &'a Self> + Clone, len: usize) -> Self
    where
        Self: 'a;
}
```

`Location::new` receives an iterator over child locations from right to left. If a production `A : x y z` is reduced, the iterator yields `z`, then `y`, then `x`, and `len` is `3`. The returned value becomes the location of `A`.

When `len` is `0`, RustyLR is creating a zero-width location, such as for an empty production or end-of-file marker. A common convention is to return an empty span at the end of the previous stack location. The built-in `std::ops::Range<T>` implementation follows that convention, so byte spans can usually be enabled directly:

```rust
%location std::ops::Range<usize>;
```

To feed locations, use `feed_location` instead of `feed`:
```rust
context.feed_location(token, span);
```

`NoAction` means the CFG cannot consume the lookahead terminal and leaves the parser stack unchanged. `ReduceAction` means the terminal was grammatically feedable, but runtime execution failed. Only `NoAction` can enter panic-mode recovery.

Within reduce actions, access symbol spans using the `@` prefix:
```rust
Expr(i32) : e1=Expr '+' e2=Expr {
    println!("Start/End position: {:?}", @$); // Location of this Expr
    println!("Left operand position: {:?}", @e1);
    e1 + e2
};
```

---

## Variable Substitution

You can use variables prefixed with `$` inside any RustCode block in the grammar. This includes:
- `%tokentype`
- `%location`
- `%userdata`
- `%error`
- `%token` terminal definitions
- Non-terminal production return types
- Reduce actions

### Supported Variables
- `$tokentype` -> Evaluates to the type defined by `%tokentype`.
- `$location` -> Evaluates to the type defined by `%location` (defaults to `::rusty_lr::DefaultLocation`).
- `$userdata` -> Evaluates to the type defined by `%userdata` (defaults to `()`).
- `$error` or `$errortype` -> Evaluates to the type defined by `%errortype` / `%error` (defaults to `::rusty_lr::DefaultReduceActionError`).
- `$NonTerminalName` -> Evaluates to the `ProductionType` defined for `NonTerminalName`.
- `$terminal_name` -> Evaluates to the match pattern/definition of `<terminal_name>`.

### Substitution Errors
- **Circular Dependency**: If you introduce circular dependencies among type/definition variables, a compile-time error (`CircularDependency`) is returned.
- **Max Depth Exceeded**: A maximum recursion limit of `100` is enforced to prevent infinite compilation loops. If exceeded, a compile-time error (`MaxSubstitutionDepthExceeded`) is returned.

### Example
```rust
%tokentype Token;
%userdata MyUser;
%error MyError;
%token a Token::A;

Expr($tokentype) : a { $tokentype };
Term($location) : a { $location };
Rule($userdata) : a { $userdata };
```

### Extracting Terminal Values (Syntax Sugar)

In formal grammar, a **Terminal Symbol** (often called a **token** in parser generators) represents an indivisible unit of input from the lexer. When defining a terminal symbol using `%token`, you typically wrap it inside an enum variant. For example:
```rust
%tokentype Token;
%token ident Token::Ident(ident);
```

Notice that the variable bound inside the pattern `Token::Ident(ident)` has the exact same name as the terminal symbol `ident`.

Inside a reduce action, you can use variable substitution to easily match and extract this inner value into a local variable without writing out the full boilerplate `let Token::Ident(ident) = ...`:

```rust
Rule(ResultType) : ident {
    let $ident = ident else {
        unreachable!("Expected ident token");
    };
    // Now you can use the extracted `ident` value directly!
    println!("Ident value: {}", ident);
}
```

Because `$ident` expands directly to the terminal's pattern stream (`Token::Ident(ident)`), the line `let $ident = ident else { ... };` automatically expands to:

```rust
let Token::Ident(ident) = ident else {
    unreachable!("Expected ident token");
};
```

This syntax sugar is extremely useful for reducing boilerplate code when processing token streams in your compiler's parser rules.

---

## Advanced Parser Controls

The controls in this section are useful for ambiguous grammars, parser-mode tuning, or conflict cases that cannot be expressed cleanly with ordinary precedence declarations. Most grammars can start without these directives.

### Memory Optimization with `box`

Internally, the generated parser stores all semantic values (the `%tokentype` and all non-terminals' `ProductionType`s) in a single unified `enum` representing the parser's data stack.

Because the memory footprint of a Rust `enum` is dictated by its largest variant, if even one `ProductionType` is exceptionally large (e.g., a large AST struct), the size of *every* stack slot will inflate. This can result in significant memory waste and performance degradation.

To avoid this, you can write the `box` keyword in front of `%tokentype` or any non-terminal's `ProductionType` (inside the parentheses, e.g. `(box Type)`). The parser generator will automatically box that type in the data enum (generating `Box<Type>`), and will automatically wrap (`Box::new(...)`) or unwrap (`*val`) it in reduce actions so that you do not have to write `Box::new` or dereference it yourself:

```rust
%tokentype box MyToken;

Expr (box MyLargeASTNode)
    : left=Expr '+' right=Term {
        // `left` and `right` are automatically unboxed (of type `MyLargeASTNode`),
        // and the returned value is automatically wrapped in a `Box::new`.
        MyLargeASTNode::Binary(left, right)
    }
    ;
```

### Custom Token Ranges

When defining ranges of custom tokens (e.g. `[zero-nine]`), the range ordering is determined by the **declaration order of your `%token` directives**, rather than the inherent values of the enum elements.

If tokens are declared as:

```rust
%token zero Token::Num(0);
%token one  Token::Num(1);
%token two  Token::Num(2);
// ...
%token nine Token::Num(9);
```

The range `[zero-two]` matches `zero`, `one`, and `two`.

For ordinary grammars, prefer explicit terminal sets like `[zero one two]` unless declaration-order ranges materially simplify the grammar.


### GLR Parser Generation

```
%glr;
```

Enables Generalized LR (GLR) parser generation. By default, the parser explores competing actions at runtime. [Conflict policies](#diagnostic-suppression) can reject unresolved conflicts during generation.

By default, `%glr;` generates `<Start>Context` as an alias of `<Start>DfsContext` (`rusty_lr::parser::nondeterministic::DfsContext`), which uses **Lazy-Backtracking GLR** (depth-first backtracking): it advances one active branch at a time, creates lazy checkpoints at conflict points (cloning branch-local `UserData`), replays buffered inputs on failure, provides `discard_branch(&mut self) -> Option<UserData>` to reject the current branch and advance to the next valid branch, and returns `Result<(), ParseError>` from `feed()`/`feed_location()` with a single-result `accept()`. On deterministic spans without live checkpoints it performs zero token buffering and zero `UserData`/stack cloning (approaching deterministic parser performance), while failing after a long ambiguous span replays buffered tokens from the checkpoint. Its `&self` query methods (`can_feed`, `can_accept`, `can_panic`, `expected_token`) simulate unvisited checkpoints across buffered tokens using pure CFG transitions without running reduce actions, so unvisited checkpoints that would fail semantically on an earlier buffered token may temporarily still appear in those queries until replayed.

For cases where all ambiguous parse trees are needed simultaneously, `%glr;` also generates an optional breadth-first `<Start>BfsContext` (`rusty_lr::parser::nondeterministic::BfsContext`) sharing the same parsing tables, with `accept_all()` and `FeedSuccess::errors`.

For the full GLR guide, see [GLR.md](GLR.md).

### Advanced GLR Reduce Controls

A reduce action receives `lookahead` as a `&TerminalSymbol<TokenType>`. It can refer to a user token or a special symbol such as `error`.

You can inspect the lookahead token that triggered the current reduction:

```rust
Expr(i32) : Term {
    if let Some(next_token) = lookahead.to_term() {
        println!("Lookahead is: {:?}", next_token);
    }
    Term
};
```

Returning `Err` rejects only the current branch. A competing shift remains available even if all reductions fail. See [branch pruning](GLR.md#advanced-dynamic-ambiguity-resolution) for an example.

**Migration:** The mutable `shift` binding has been removed. If you previously used `*shift = false` to enforce associativity, declare `%left` or `%right`. For a dynamic condition, check it in the production that must reject the input. Simply deleting the assignment can allow previously rejected parses. Regenerate parsers after upgrading.

### Rule Priority

```rust
Expr
    : Expr '+' Expr %dprec 2
    | Expr '*' Expr %dprec 1
    ;
```

Assigns static priority numbers to rules to resolve reduce/reduce conflicts. If two rules can be reduced at the same time, the parser resolves the conflict by choosing the rule with the highest `%dprec` value (default is `0`).

Use `%dprec` for reduce/reduce conflicts in advanced or GLR-oriented grammars. For ordinary expression parsing, operator precedence declarations are usually clearer.

### LALR Parser Generation

```
%lalr;
```

Forces RustyLR to generate LALR(1) parsing tables. By default, RustyLR builds minimal-LR(1) (IELR-style) tables, which provide full LR(1) parsing strength while keeping table sizes close to LALR(1).

Use `%lalr` when you specifically need LALR behavior or want to compare generated tables with a traditional LALR parser generator. With `%lalr;`, RustyLR checks whether a conflict was introduced by merging LR(1) states. If every cell in the reported group was conflict-free before merging, the diagnostic suggests removing `%lalr;`. This works for both deterministic and GLR parsers. See the [example grammar](example/diagnostics/lalr.rustylr).

### Diagnostic Suppression

In a `%glr;` grammar, use `%deny` to turn selected [conflict diagnostics](GLR.md#conflict-severity-and-suppression) into generation errors.

- `%deny conflicts;` rejects every unresolved shift/reduce or reduce/reduce conflict, including cases that more lookahead could resolve.
- `%deny ambiguity;` rejects only confirmed ambiguity. The search has limits, so a successful build cannot guarantee an unambiguous grammar.

```rust
%glr;
%tokentype char;
%start E;
%deny conflicts;
%allow shift_reduce_conflict('+');

E: E '+' E | 'n';
```

Here the exception allows the conflict on `'+'`. A conflict on another terminal still fails generation. With `%deny ambiguity;` alone, a pair that requires two tokens of lookahead remains a hint. If both policies appear, `%deny conflicts;` takes precedence. Neither policy changes precedence resolution or runtime behavior.

Greedy and lazy quantifiers set the exploration order. Both alternatives remain available, so `%deny conflicts;` still rejects the conflict. For example, `S: 'a'* 'a'*;` and `S: 'a'*? 'a'*;` both admit two parses of `a`. Both fail under `%deny ambiguity;` as well.

These policies and the conflict aliases below apply only to GLR diagnostics. In deterministic mode, unresolved conflicts are always errors. Neither `%deny ambiguity;` nor `%allow` relaxes this requirement.

`%allow` applies before `%deny` regardless of declaration order. The shorter names `shift_reduce_conflict` and `reduce_reduce_conflict` are aliases for `shift_reduce_conflict_glr` and `reduce_reduce_conflict_glr`.

#### Suppressing a diagnostic

```
%allow <diagnostic_name>;
%allow <diagnostic_name>(<target>);
```

Suppresses specific compile-time warnings or informational diagnostics. If an unknown diagnostic name is provided, RustyLR will trigger a compile-time error to catch typos.

- **Global Suppression**: Using `%allow <diagnostic_name>;` suppresses all occurrences of that diagnostic globally.
- **Targeted Suppression**: Using `%allow <diagnostic_name>(<target>);` suppresses the diagnostic only for a specific target. The target can be a non-terminal identifier (e.g. `MyRule`), a terminal literal (e.g. `'+'` or `b'c'`), a character/byte range literal (e.g. `'a'-'z'` or `b'a'-b'z'`), or a terminal set (e.g. `[ 'a'-'z' '+' ]`).

For a conflict on the remaining token values displayed as `<Others>`, use a complement set. For example, when `num` is the only declared token, `%allow reduce_reduce_conflict_glr([^num]);` targets all other token values.

For conflicts on the end-of-input terminal, use the bare `$` target. For example, `%allow reduce_reduce_conflict_glr($);` suppresses reduce/reduce conflicts at EOF. Use `'$'` to target a literal dollar character instead.

The default build summary suggests a directive for the highest-priority group. For example, `%allow shift_reduce_conflict_glr('+');` hides every GLR shift/reduce conflict on `'+'`. Check the DFS order with `rustylr --analyze src/grammar.rustylr` before applying the suggestion or the equivalent editor quick fix. Greedy and lazy quantifiers affect exploration order and leave diagnostics enabled.

Macros, build scripts, the CLI and the language server apply suppression before grouping conflicts. The remaining terminals determine each group's [diagnostic level](GLR.md#conflict-severity-and-suppression) and examples. Suppression leaves parser actions and DFS order unchanged. Unresolved deterministic conflicts remain errors.

#### Valid Diagnostic Names

- **Warnings:**
  - `nonterm_unreachable`: A non-terminal is defined but cannot be reached from the start symbol.
  - `unused_nonterm_data`: A non-terminal has a data type defined, but that data is never utilized in any reduce actions.
  - `nonterm_unproductive`: A non-terminal is defined but cannot derive any sequence of terminal symbols.
  - `unused_terminals`: Terminals that are defined but never used in any grammar rule.
  - `lazy_quantifier_without_glr`: A lazy quantifier (`*?`, `+?`, `??`, `$sep(..., *?)`, or `$sep(..., +?)`) is used without `%glr;`, where it has no effect on deterministic LR parsing.
- **Infos:**
  - `terminals_merged`: Info about terminals being merged into a terminal class.
  - `redundant_rule_removed`: Info about a production rule being optimized out due to terminal class rules merging.
  - `unit_production_eliminated`: Info about a single non-terminal rule being replaced directly by its child rule.
  - `glr_optional_expanded`: Info about an auto-generated optional pattern being expanded to avoid a zero-consuming GLR reduce cycle.
  - `reduce_reduce_conflict_resolved`: Info about a reduce/reduce conflict resolved via precedence.
  - `shift_reduce_conflict_resolved`: Info about a shift/reduce conflict resolved via precedence.
- **GLR conflicts** (warning, note or hint depending on the evidence in each group)
  - `shift_reduce_conflict_glr`: A shift and a reduction compete on the same lookahead terminal.
  - `reduce_reduce_conflict_glr`: Two or more reductions compete on the same lookahead terminal.

#### Example

```
%allow nonterm_unreachable(UnusedRule);      // Suppress unused warning specifically for UnusedRule
%allow unused_terminals('+');                // Suppress unused warning specifically for terminal '+'
%allow unused_terminals([ 'a'-'z' '+' ]);    // Suppress unused warning specifically for set [ 'a'-'z' '+' ]
%allow terminals_merged('a'-'z');            // Suppress merged info specifically for character range 'a'-'z'
%allow shift_reduce_conflict_resolved('+');   // Suppress resolution info specifically for terminal '+'
%allow nonterm_unproductive;                 // Suppress all unproductive warnings globally
```
