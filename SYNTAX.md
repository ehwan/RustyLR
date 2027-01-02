# Syntax

A RustyLR grammar describes which tokens form a valid input and what Rust value to build from them. For a complete project, start with the [first parser](README.md#your-first-parser). See [how backtracking works](README.md#how-backtracking-works) for what happens when the grammar allows more than one choice.

## Quick reference

| Task | Syntax |
| --- | --- |
| Define the input | [`%tokentype`](#token-type-must-defined), [`%token`](#token-definition-must-defined), [`%start`](#start-symbol-must-defined) |
| Write a rule | [Productions](#production-rules), [return types and `_`](#productiontype-optional), [actions](#reduceaction-optional) |
| Match a sequence | [Sets, groups, `*`, `+`, `?` and `$sep`](#patterns), [counted repetition](#counted-repetition), [discarding values with `!`](#discarding-values) |
| Match whitespace and comments | [Place gaps between words and punctuation](#whitespace-and-comments) |
| Use a value in Rust | [Names and positions](#named-variables), [Following tokens](#advanced-glr-reduce-controls), [`$` substitutions](#variable-substitution) |
| Choose storage for generated values | [`$allocator` and `allocator`](#allocator-type-optional) |
| Report an error | [`%location` and `@`](#location-tracking), [`%error`](#error-type-optional), [recovery with `error`](#panic-mode-error-recovery) |
| Choose between parses | [`%left`, `%right`, `%precedence` and `%prec`](#operator-precedence), [`%dprec`](#rule-priority), [greedy and lazy matches](#greedy-and-lazy-quantifiers) |
| Combine alternative subtrees | [`%merge`](#merge) |
| Control generation | [`%allow` and `%deny`](#diagnostic-suppression), [`%optimize`](#optimization-levels), [`box`](#memory-optimization-with-box) |

## Grammar files

A standalone `.rustylr` file has two sections. Put Rust imports and type definitions above `%%`. Put directives and productions below it. Keep the separator on its own line even if the Rust section is empty.

```rust
#[derive(Debug, Clone)]
pub enum Token {
    Number(i32),
    Plus,
}

%%
%tokentype Token;
%token number Token::Number(_);
%token plus Token::Plus;
%start Sum;

Sum(i32)
    : Sum plus Value { Sum + Value }
    | Value
    ;

Value(i32) : number {
    let Token::Number(n) = number else { unreachable!() };
    n
};
```

Save the file as `src/grammar.rustylr`. Run [`rustylr src/grammar.rustylr src/parser.rs`](rusty_lr_executable/README.md#generate-a-parser) to generate the Rust module. Run `rustylr --analyze src/grammar.rustylr` to check the grammar without writing a file.

Most examples below show just the part of a grammar you would change.

<a name="token-type-must-defined"></a>

### Token type

`%tokentype Token;` sets the type of tokens consumed by `parse()`. The type must be in scope in the generated module. All contexts share the same token type, so it cannot depend on [`$allocator`](#allocator-type-optional), even through another substitution. For example, use `%tokentype Token<Global>;` if your token uses the global allocator.

Tokens and stored semantic values must implement `Clone`.

For character or byte input, use `%tokentype char;` or `%tokentype u8;`. Write literals and ranges directly in rules. RustyLR rejects `%token` declarations for these two types.

<a name="token-definition-must-defined"></a>

### Token definitions

`%token name pattern;` names a terminal. RustyLR uses the pattern in a Rust `match` to classify the incoming token. The value available to an action is the **whole token**, including any fields the pattern ignores.

```rust
%tokentype WrappedToken;
%token number WrappedToken { value: Token::Number(_), .. };
%token plus   WrappedToken { value: Token::Plus, .. };
```

Here an action can still read `number.span` if `WrappedToken` carries a span. You can also [reuse the match pattern](#extracting-terminal-values) to extract a field. Tokens outside the declared patterns can match `.` or a negated [terminal set](#terminal-sets).

The **first matching declaration wins** at every optimization level. Put a narrower pattern first if you want it to take priority.

```rust
%token plus   Token::Plus;
%token zero   Token::Number(0);
%token number Token::Number(_);
```

Here `Token::Number(0)` matches `zero`. Moving `number` before `zero` makes it match `number` instead. RustyLR classifies a token before checking which terminals the parser expects. Even if no production uses `zero`, the parser never retries the token as `number`. With the order shown, both `.` and `[^number]` accept `Token::Number(0)`.

<a name="start-symbol-must-defined"></a>

### Start symbols

`%start Sum;` selects the nonterminal that must match the entire input. Each start must be able to derive a finite sequence of tokens, possibly empty. You can expose multiple entry points to the same grammar.

```rust
%start Expr;
%start Stmt;
```

Use `ExprContext` to parse an expression or `StmtContext` to parse a statement. Each returns its own start value. Hover over the generated context in your Rust editor or open its Rustdoc to see the accepted input, the result type, and the location type. See [finishing a parse](README.md#one-result-or-many).

## Production rules

A production defines one way to recognize a nonterminal. Write the name and optional result type on the left, followed by `:`. Separate alternatives with `|` and end the rule with `;`. An empty alternative consumes no input.

```rust
Sign(i32)
    : '-' { -1 }
    | '+' {{ 1 }}
    |     { 1 }
    ;
```

Here `Sign` returns `1` when the sign is absent.

In `Choice: 'a' | | 'b';`, the middle alternative also accepts empty input. The `empty_alternative` warning points to the two separators. Remove one `|` to require a letter. If the empty choice is intentional, you can keep its position and write `%allow empty_alternative(Choice);`. A comment between the bars still leaves an empty alternative. An action, `%prec` or `%dprec` marks an explicit alternative. The warning skips the first and last alternatives.

Put production modifiers after the patterns and before the action. Each alternative can have one [`%prec`](#explicit-precedence-prec) and one [`%dprec`](#rule-priority), in either order.

Avoid repeating a pattern that can match empty input. A cycle of reductions that can repeat without consuming a token prevents the parser from making progress. RustyLR rejects such cycles if it cannot safely expand the optional patterns involved.

<a name="productiontype-optional"></a>

### Result types

| Declaration | Meaning |
| --- | --- |
| `Digit: ['0'-'9'];` | Recognize a digit without keeping a value. |
| `Digit(char): ['0'-'9'];` | Return the matched character. |
| `Digit(_): ['0'-'9'];` | Infer the type from the forwarded character. |

In `Pair(char): Digit '!' { $1 };`, the action reads the value of `Digit`. If you use the first declaration, `valueless_reference` points to `$1`. Use either of the other two declarations to return a character. A location such as `@1` is available even when the symbol has no value. RustyLR checks the declared type before inlining the rule.

A production that forwards one value, including an identity action like `{ $1 }`, can supply the type for `_` even when other alternatives compute a result. Rust checks those actions against the inferred type. RustyLR tries forwarding first. A type learned later from a tuple or a qualified `Some` does not restart that step.

When forwarding leaves a result unknown, RustyLR looks at the expressions that supply it. With `_` and no action, two or more values form a tuple in input order, just as in a [pattern group](#pattern-groups). Use [`!`](#discarding-values) to exclude punctuation.

```rust
Pair(_): 'a' ','! 'b' | x='c' y='d' { (y, (x)) };
MaybePair(_): Pair { ::core::option::Option::Some(Pair) }
            |      { ::core::option::Option::None };
```

Here `Pair` returns `(char, char)`. The fully qualified `Some` supplies the element type for `None`. For an optional pattern, [`Pair?`](#repetition-and-lists) produces the same result type. Use an explicit type for unqualified constructors such as `Some(x)` and `None` when no forwarding alternative supplies it.

```rust
Span(_): digits=['0'-'9']+ { let n = digits.len(); (n, @digits) };
Level(_): prev=Level '+' { prev.wrapping_add(1) }
        | 'x' { 0u32 };
Flag(_): c=['a' 'b'] { if c == 'a' { 1u8 } else { 0 } };
```

`Span` returns a `usize` and the owned [child location](#location-tracking). The literal `0u32` supplies a starting type for `Level`. RustyLR checks the recursive step with that type. In `Flag`, the two branches agree on `u8`. A bare `0` alone supplies no starting type.

This second step requires agreement across alternatives and returning branches. A branch that exits the action with `return` supplies no evidence. Rust still checks its return value. RustyLR recognizes the following cases.

* Named and positional values, child locations, parentheses, blocks, local bindings, tuple construction, tuple fields and tuple unpacking. RustyLR can also see expressions and types already substituted by an enclosing `macro_rules!` macro.
* Nonempty array literals of one element type, repeated elements with a literal length such as `[1u64; 12]`, and array or slice elements selected by an integer literal or a known `usize`.
* Boolean, character, byte and string literals, suffixed numeric literals and casts or local annotations naming primitive types. For example, `b"ok"` gives `&'static [u8; 2]`. Declare `&'static [u8]` explicitly if the public result should be a slice.
* Comparisons, logical operators, primitive arithmetic, integer shifts and selected integer methods such as `wrapping_add`. An unsuffixed number needs a compatible numeric type from another operand, branch or alternative. A negated integer needs a signed type.
* Simple `if` and `match` results. A pattern can hide an outer binding even when RustyLR cannot determine the type of the new local.
* On generated repetitions, `len()`, `is_empty()` and the seed of `into_iter().fold(seed, step)`. On generated optionals, `is_some()`, `is_none()`, the default of `map_or(default, f)` and the element type of `expect`, `unwrap`, `unwrap_or`, `unwrap_or_else` and `unwrap_or_default`. Inferring the result does not allow moving or skipping the computation.

For direct recursion, an independent alternative must supply the type. RustyLR checks that the recursive alternatives preserve it. This also works for tuples and arrays.

```rust
Cells(_): prev=Cells '+' { [prev[0] + prev[1]; 12] }
        | 'c' { [1u64; 12] };
Entry(_): xs=Cells? ';' { xs.unwrap_or_default() };
```

Except for bare primitive names and their `::core::primitive` equivalents, use the same type spelling in each alternative. RustyLR cannot resolve imports, expand macros or perform general trait lookup. For custom method signatures, implicit coercions, unseeded cycles or expressions that exceed the inference depth or expansion limit, write the intended result type explicitly.

If inference fails, RustyLR points to the result declaration and shows the type of each alternative it can resolve. For example, with `%tokentype char;`, the first alternative below returns `(char, char)` and the second returns `char`.

```rust
Entry(_) : '('! Name ')' | Name ;
Name(char) : ['a'-'z'];
```

To return just the name, write `'('! Name ')'!`. If the result depends on another unresolved rule, RustyLR follows the dependency and points to the rule that needs a type. For a cycle, give one rule a concrete type. For an action outside the supported expressions, declare the intended type so Rust can check it.

<a name="reduceaction-optional"></a>

### Reduce actions

A Rust block at the end of an alternative defines its reduce action. RustyLR may skip [unused value construction](#discarding-values). Its final expression supplies the declared result. Use [`return Err(...)`](#error-type-optional) to reject a parse.

```rust
Expr(i32)
    : left=Expr '+' right=Term { left + right }
    | Term
    ;
```

The second alternative forwards `Term` automatically. With an explicit result type, you can omit the action when exactly one pattern carries a value.

Treat a reduce action as a deterministic computation over the production's child values, their [locations](#location-tracking) and the location of the reduction itself. Its semantic outcome is a value or an [action error](#reduce-action-errors). Even an empty production with a constant success value can reject an input based on its location.

```rust
%tokentype char;
%location core::ops::Range<usize>;
%error &'static str;
%start S;

S: 'a' Check! 'b';
Check(u8): {
    if @$.start > 2 { return Err("limit"); }
    7
};
```

Here `!` discards the `7`. The rejection still matters. The parser may skip unused construction or share a computation only when it preserves the required observations. It makes no promises about logging, writes to globals or the number of calls. An alternative can be pruned before an action runs or revisited during backtracking.

## Patterns

Each pattern matches part of the input. In the tables, `P` is a pattern with value type `T`. If `P` has no value, repeating it does not create a collection of values.

| Pattern | Matches | Value |
| --- | --- | --- |
| `name` | A terminal or nonterminal | Token or declared result |
| `.` | Any single input token | Token |
| `'a'`, `b'a'` | One character or byte | `char` or `u8` |
| `"let"`, `b"let"` | A sequence of characters or bytes | No value |
| `[plus minus]`, `['0'-'9']` | One member of a set | Token |
| `[^plus minus]` | One token outside a set | Token |
| `['a'-'z'] - ['a' 'e']` | A lowercase letter except `a` or `e` | Token |
| `(P Q)` | A group of patterns | [Depends on the group](#pattern-groups) |

### Repetition and lists

| Greedy | Lazy | Count | Value |
| --- | --- | --- | --- |
| [`P{n}`](#counted-repetition) | `P{n}?` | Exactly `n` | `Vec<T, $allocator>` |
| [`P{m,n}`](#counted-repetition) | `P{m,n}?` | From `m` through `n`, inclusive | `Vec<T, $allocator>` |
| `P?` | `P??` | Zero or one | `Option<T>` |
| `P*` | `P*?` | Zero or more | `Vec<T, $allocator>` |
| `P+` | `P+?` | One or more | `Vec<T, $allocator>` |
| `$sep(P, Sep, *)` | `$sep(P, Sep, *?)` | Zero or more, separated by `Sep` | `Vec<T, $allocator>` |
| `$sep(P, Sep, +)` | `$sep(P, Sep, +?)` | One or more, separated by `Sep` | `Vec<T, $allocator>` |

`$sep(P, Sep)` defaults to `*`. The vector contains the items in input order and omits separators. This rule accepts `()` and `(1,2,3)` when `Expr` returns `i32`.

```rust
Args(Vec<i32, $allocator>) : '('! items=$sep(Expr, ',') ')'! { items };
```

The `+` and `+?` forms require at least one **item**. An item that can match empty input can satisfy that requirement without consuming a token.

```rust
Fields : $sep(Field, ',', +);
Field  : ['a'-'z']*;
```

Here `nullable_list_item` points to `Field` in the list. The empty string has one empty field and `,` has two. Change `*` to `+` in `Field` to require a letter in each field. Use `%allow nullable_list_item(Fields);` if empty fields are intentional. The check follows grammar rules, including forward references. A Rust action can still reject a reading.

For a [context allocator](#allocator-type-optional), `Word(_): ['a'-'z']+;` infers `Vec<char, $allocator>`. Standard `Vec<char>` fixes the allocator to `Global`, even though the generated parser must work with other allocators. The `list_allocator` warning checks a literal `Vec<T>` with a simple element name when every alternative directly forwards a matching list. If you need a global vector, convert it explicitly in an action, for example `{ $1.into_iter().collect() }`.

The language server offers to replace `Vec<T>` with `_` for an independent start symbol in a grammar without a Rust prelude. It skips declarations referenced elsewhere and types containing comments or line breaks.

Add `trailing` to allow one separator after the last item of a nonempty list. For example, when `Expr` matches a letter, this rule accepts `()`, `(a)`, `(a,b)`, `(a,)` and `(a,b,)`. It rejects `(,)`, `(a,,b)` and `(a,,)`.

```rust
Args(Vec<char, $allocator>) : '('! items=$sep(Expr, ',', *, trailing) ')'! { items };
Expr(char) : ['a'-'z'];
```

`$sep(Expr, ',', trailing)` is shorthand for the same pattern. Use `+, trailing` to require at least one item. A comma alone in `$sep(Expr, ',',)` still means the default `*` without a trailing separator.

With `trailing`, both the item and the separator must consume input. An empty item could make a lone separator valid, and an empty separator could give the same list two parses. Each matched separator follows the [rules for discarded values](#discarding-values). Its value is omitted from the vector, and the [location](#location-tracking) `@items` includes any final separator.

If the following pattern can also consume the separator, the grammar can have a [shift/reduce conflict](#resolving-conflicts). For example, `$sep(Expr, ',', +, trailing) ','?` can match `a,` in two ways. The greedy form tries the comma as part of the list first. The [lazy](#greedy-and-lazy-quantifiers) forms `+?, trailing` and `*?, trailing` try ending the list first.

### Counted repetition

Use `Digit{2,4}` for two to four decimal digits and `Hex{8}` for exactly eight hexadecimal digits. A count applies to the whole preceding pattern. For example, `(Digit Digit){2}` matches four digits in two pairs.

```rust
%tokentype u8;
%start Field;
%start Color;

Digit(u8): d=[b'0'-b'9'] { d - b'0' };
Hex(u8): [b'0'-b'9' b'a'-b'f' b'A'-b'F'];
Field(Vec<u8, $allocator>): Digit{2,4};
Color(Vec<u8, $allocator>): bytes=Hex{8} { bytes };
```

`Field` accepts `07`, `123` and `1234`. It rejects `7`, `12345` and `12x`. The vector keeps the values in input order. Append [`!`](#discarding-values) to discard them. A [location](#location-tracking) such as `@bytes` covers the whole repetition.

Bounds are unsuffixed decimal integers from 0 through 256. The lower bound must be at most the upper bound. `P{0}` matches empty input. Use `P*` or `P+` for unbounded repetition. The generator limits the size of each expansion and shares blocks for wide ranges.

The [greedy and lazy](#greedy-and-lazy-quantifiers) rules apply at each possible stopping point. With `Digit{2,4} Digit`, the input `123` succeeds by leaving `3` for the last digit. With `Digit{2,4} Digit+`, the input `12345` gives lengths 4, 3 and 2 for the first pattern in enumeration order. `Digit{2,4}? Digit+` tries 2, 3 and 4.

**Migrating numeric actions.** After a pattern, both `Hex{8}` and `Hex { 8 }` mean eight occurrences. At the end of an alternative, RustyLR warns when the same block could have been a [reduce action](#reduceaction-optional). Write `Hex {{ 8 }}` to match one `Hex` and return the number 8, or `Hex{8,8}` to make the count explicit. An action with an expression such as `{ x + 1 }` and an integer block on an empty alternative remain actions.

The language server offers both interpretations as quick fixes for each `ambiguous_repetition` warning. Both preserve comments, spacing and the spelling of the number. For example, the fixed repetition for `Hex { 0_8 }` is `Hex { 0_8,0_8 }`. The [`%allow` quick fix](#diagnostic-suppression) silences the warning for the entire nonterminal and leaves the repetition unchanged.

### Greedy and lazy quantifiers

When the parser can extend a match or finish it, a greedy quantifier tries to extend it first. A lazy one tries to finish first. Both keep the other choice available for [backtracking](README.md#how-backtracking-works).

```rust
Comment(Vec<char, $allocator>) : "/*" body=.*? "*/" { body };
```

In `/*a*//*b*/`, the lazy body tries the closing delimiter after `a` first. The rest of the grammar determines whether that choice succeeds. Parentheses change the meaning of a suffix. `P*?` is a lazy repetition, while `(P*)?` is an optional repetition with type `Option<Vec<T, $allocator>>`.

Nested optionals keep their separate choices. For example, in `S: ('x'?)? 'y';`, the input `y` can skip the outer optional or take it and skip the inner one. Both successes appear in `parse_all()` even when the value of the optional is unused. The input `xy` has just one reading. See the [result order guarantee](RUNTIME.md#result-order).

The same choice applies to an optional prefix, even when RustyLR expands it to avoid an infinite sequence of empty reductions.

```rust
Expr : 't' | '!' 't' | '!'? Expr '&' Expr;
```

On `!t&t`, `'!'?` tries to consume `!` as the optional prefix first. With `'!'??` the parser first tries to leave it for the atom `'!' 't'`. Both readings remain available. When two readings take the same prefix, its quantifier gives no preference between groupings of `&`. Use [operator precedence](#operator-precedence) to choose an associativity.

The local preference also applies if the atom starts with an empty reduction. For example, replacing `'!' 't'` with `Empty '!' 't'` and adding `Empty: ;` gives the same first reading. A recursive prefix such as `E?` in `E: 't' | E? E '&' E;` can reach the same choice again before reading anything. In that case RustyLR expands both alternatives without making an empty decision at each recursive level. The quantifier imposes no order on those nesting depths.

The optional item itself can also start with an empty reduction. For example, `Prefix: Empty '!';` can still make the same greedy or lazy choice as `'!'`. RustyLR first checks all expanded choices together against the ordinary productions. It can then leave a choice implicit if the item can match empty input or start with `error`, if a separate decision could introduce a cycle, or if it would change which actions survive precedence or `%dprec`. The conflict can arise several tokens after the prefix. RustyLR also leaves the choice implicit when the split could give [recovery](#panic-mode-error-recovery) two copies of a failed prefix. For example, in `Line: Expr ';' | error ';';`, `!;` should yield just one recovered line.

Unrelated conflicts, even within the same start symbol, leave the preference intact. For instance, adding `%start Sum; %left '+'; Sum: 'n' | Sum '+' Sum;` to the example above leaves both readings of `!t&t` in the same order.

An internal decision added for a simple prefix never participates in `%dprec` pruning. A preference already present at a shift/reduce conflict takes priority over one introduced by expansion. Among competing preferences of the same kind on the same token, the parser tries the reduction first. See [memory use for repetitions](#memory-use-for-repetitions) for long lists.

### Terminal sets

Use `[plus minus]` for a choice of terminals and `[^plus minus]` for its complement. Both sides of `-` in a set difference must denote terminal sets. Bind a set explicitly to give it a name.

```rust
Op(Token) : op=[plus minus] { op };
```

Subtracting a complement keeps the intersection. For example, `['a' 'b']-[^'b' 'c']` matches only `'b'`. The expression `['a']-[^'b']` matches no token.

RustyLR checks the written entries before combining them.

- `mixed_case_range` flags ranges like `['A'-'z']`. They include six punctuation characters between `Z` and `a`. Use `['A'-'Z' 'a'-'z']` for ASCII letters. This check skips the operands of a set difference, which may remove the punctuation.
- `overlapping_set_items` points to a later item that includes an earlier terminal. For example, `['a'-'f' 'c'-'m']` matches the same characters as `['a'-'m']`. The overlap adds no extra parse.

`empty_terminal_set` checks the resulting set. With `%tokentype u8;`, `[^b'\x00'-b'\xff']` excludes every byte. For a custom token type, the complement of all named terminals can still match other Rust values.

An empty set cannot consume a token or match the empty string. In `S: ['a']-[^'b'] | 'x';`, only `'x'` can succeed, even with `%optimize none;`. If the empty set leaves a start symbol without any finite derivation, the existing start-symbol error takes priority.

### Custom token ranges

Character and byte ranges such as `['0'-'9']` and `[b'0'-b'9']` use literal values. Named ranges follow **declaration order**. With these declarations, `[zero-two]` includes `one`.

```rust
%token zero Token::Number(0);
%token one  Token::Number(1);
%token two  Token::Number(2);
```

### Pattern groups

Parentheses group a sequence or alternatives, as in `(P Q | R)`. An alternative with one value forwards it. Several values form a tuple in order. An alternative with no values contributes no value. A group yields a value only when all alternatives agree on its type.

```rust
Pair((i32, i32)) : pair=(Expr ','! Expr) { pair };
```

### Discarding values

Append `!` to match a pattern without keeping its value. Here the parentheses still have to match. Only `Expr` supplies a value, so the action is implicit.

```rust
Atom(i32) : '('! Expr ')'!;
```

When no action or result needs a value, RustyLR can skip the work that builds it. For example, in `Root: Pair! '!';`, an action such as `Pair((char, char)): a='a' b='b' { (a, b) };` can disappear. Discarding a value cannot suppress a [branch rejection](#reduce-action-errors). A `return Err(...)` or `?` inside `Pair` can reject the input even with `Pair!`.

The generator follows value dependencies backwards from the start results, merge inputs and actions that must run. A cycle of rules forwarding only to each other can lose its payload when nobody needs it. This leaves the grammar rules and their [locations](#location-tracking) available for parsing.

RustyLR recognizes simple value construction such as tuples, arrays and struct literals. Calls, macros, overloaded operators and unfamiliar syntax keep the action. Pass the names of required bindings to macros explicitly. RustyLR recognizes captures such as `format!("{value}")`, but cannot see names synthesized during macro expansion.

Rust still checks the types of discarded value expressions. For example, `Item(i32): 'x' { "wrong" };` fails Rust type checking even if the only occurrence is `Item!`. The generator can put the expression in an uncalled function with the original binding and result types. It also does this when a [repetition](#memory-use-for-repetitions) uses a count or a fold internally, so Rust checks the original vector operations. Run `cargo check` on the generated parser for these diagnostics. Grammar analysis alone does not invoke rustc.

Keep parsing decisions independent of logging, side effects of implicit conversions and the lifetime of intermediate values. Optimization can change when or whether a value is built, cloned or dropped. Return required information through a semantic value.

### Whitespace and comments

When parsing characters directly, define a rule without a result type for whitespace and comments. Use it once at each boundary where they are allowed. Here `Gap` follows the opening parenthesis, each argument and each comma.

```rust
%%
%tokentype char;
%start Args;
%deny conflicts;

Args(_) : '('! Gap $sep((Arg Gap), (',' Gap)) ')'!;
Arg(String) : text=(['a'-'z']+ | '"'! [^'"']* '"'!) { text.into_iter().collect() };
Gap : ([' ' '\t' '\r' '\n'] | '#' [^'\n']* '\n')*;
```

In a gap, `#` starts a comment that must end with `\n`. Quoted arguments preserve spaces and `#` and have no escape sequences. To allow whitespace outside the parentheses too, use `Gap Args Gap` in a separate start rule.

```rust
let mut context = parser::ArgsContext::new();
let args = context.parse("(one, # second argument\n \"two # three\")")?;
assert_eq!(args, ["one", "two # three"]);
```

The group `(Arg Gap)` forwards just the string. The [span](#location-tracking) of `Arg` excludes the gap. The parser rejects `(a b)` at `b` because the comma is missing.

The empty list `( )` has one parse. If you put `Gap $sep(Arg, ',') Gap` between the parentheses, either gap can consume the space when the [list](#repetition-and-lists) is empty. `%deny conflicts;` rejects that grammar. Without the directive, [`parse_all()`](README.md#one-result-or-many) returns two empty lists for `( )`.

## Values in reduce actions

### Named variables

Write `name=Pattern` to bind a value. An unrenamed symbol is available by its own name. For example, `Term+` binds `Term` to a vector. Use explicit names for repeated symbols, sets and groups.

```rust
Expr(i32) : left=Expr '+' right=Term { left + right };
Sum(i32)  : Term+ { Term.iter().sum() };
```

If you bind the same name explicitly more than once in an alternative, `binding_shadow` points from each new binding to the previous one. In this example, parsing `ab` returns `('b', 'b')`. Both `x` and `$2` select the second character. Likewise, `@x` and `@2` name its location.

```rust
Pair((char, char)) : x='a' x='b' { (x, $2) };
```

Use distinct names or write `($1, $2)` to keep both characters. Repeated implicit symbol names, `_` and bindings in separate alternatives do not trigger this warning. RustyLR treats `r#x` and `x` as the same name. Both spellings select the last binding for the value and its location.

Use `%allow binding_shadow(Pair);` to silence it for all alternatives of `Pair`, or `%allow binding_shadow;` for the whole grammar.

Rust locals can shadow a grammar name. In `x=Word { let id = |x: String| x; id($1) }`, both occurrences of `x` inside the closure belong to the closure. Only `$1` reads the matched word. RustyLR follows scopes for local patterns, closure parameters, match arms, loops and `if let` chains. In `let x = x;`, the initializer still reads the outer value. The language server uses the same scopes to distinguish these names in hovers and completions. Macro input and conditional bindings can keep a possible read live.

If at least one binding is implicit, `ambiguous_binding` checks whether the action actually refers to the shared name. In `Pair((char, char)): T T { (T, $2) };`, both reads select the last `T`. The same rule applies to `@T`. Write `($1, $2)` or bind `left=T right=T` and use `(left, right)`. The check skips Rust macro inputs and names that may refer to local bindings.

`unused_binding` checks explicit names in alternatives with actions. In `left=T right=T { (left, left) }`, check whether the second read should be `right`. A positional reference, a location, a format capture or a `%prec` reference can also use a binding. Prefix an intentionally unused name with `_`.

<a name="3-bison-style-positional-variables"></a>

### Positional variables

Count patterns from 1, including punctuation. In `Expr '+' Expr`, the operands are `$1` and `$3`. Use `@1` and `@3` for their [locations](#location-tracking).

```rust
Expr(i32) : Expr '+' Expr { $1 + $3 };
```

<a name="userdata-type-optional"></a>

### Passing information to a parent

For each production, compute a value or return `Err` from the child values, their locations and the location of the reduction. To carry a declaration across statements, make the preceding statements an explicit child.

```rust
Names(Vec<String>)
    : { Vec::new() }
    | Names name=Identifier ';' { Names.push(name); Names }
    ;
```

Here `Names` owns its previous result. A parent that needs both an AST and diagnostics can return a struct containing both. The [JSON example](example/json/src/parser.rustylr) returns only the diagnostics. The [pattern example](rusty_lr/examples/shared_values.rs) checks each new binding against the preceding bindings.

#### Sharing large semantic values

The [symbol table example](rusty_lr/examples/shared_values.rs) uses `rusty_lr::parser::semantic_value::Shared<T>` to share the table in a parsed prefix. Each name can match a constant or shadow one by introducing a binding. A second binding of the same name rejects that interpretation.

```rust
Pattern(PatternState)
    : Item { PatternState::initial().apply(Item)? }
    | prefix=Pattern Item { prefix.apply(Item)? }
    ;
```

When a checkpoint copies the prefix, cloning a shared field copies its handle. A mutable borrow copies the underlying table if another handle still exists. Check conditions through an immutable reference first. Use `Shared<T>` only when the timing of `Clone` and `Drop` has no semantic effect.

Run `cargo run -p rusty_lr --features derive --example shared_values`. For two initially constant names, the four successful tables have zero, one, one and two bindings. Keeping one table leaves later interpretations free to modify their own copies.

<a name="allocator-type-optional"></a>

### Choosing an allocator

Each generated context has an allocator parameter that defaults to `Global`. For example, `NameContext<A = Global>` accepts any `A: core::alloc::Allocator + Copy`. Select the allocator when constructing the context. One grammar works with multiple allocator types.

```rust
#[derive(Clone)]
pub struct MyName<A: core::alloc::Allocator> {
    pub chars: Vec<char, A>,
    pub handle: A,
}

%%
%tokentype char;
%start Name;

Name(MyName<$allocator>) : chars=['a'-'z']+ {
    let chars: Vec<char, $allocator> = chars;
    MyName { chars, handle: allocator }
};
```

```rust
let mut ordinary = NameContext::new();
let first = ordinary.parse("abc")?;
let _: &Vec<char> = &first.chars;

let mut local = NameContext::new_in(&arena);
let second = local.parse("abc")?;
drop(local);
assert!(core::ptr::eq(second.handle, &arena));
```

The handle is available for constructing values. Do not choose a result or reject a branch based on the allocator's remaining capacity, allocation history or addresses. Optimizations can change all three. Actual allocation failures follow the [runtime contract](RUNTIME.md#allocators-and-allocation-failures).

Here `arena` implements `Allocator`. Use `with_stack_capacity_in(capacity, handle)` to reserve stack space. The substitution `$allocator` names the inferred type. The binding `allocator` holds the current handle in an action. A symbol named `allocator` shadows this handle in the action. Generated repetition lists and `box` modifiers still use the context allocator. Keep the underlying storage alive until all returned values, errors and iterators have been dropped.

When returning a repetition list directly, declare `Vec<T, $allocator>` even if all current callers use `Global`. The rule must type-check for every supported allocator. A user-written `Vec<T>` always means `Vec<T, Global>`.

Use the [`try_` variant of a constructor](RUNTIME.md#allocators-and-allocation-failures) to handle allocation failures during construction. The generated `ParseError<A>` is `rusty_lr::parser::Failure<SyntaxError<A>>`. [Error handling](#locations-and-errors) during parsing is the same for all constructors and allocators. Check both the return value and each item when [enumerating results](README.md#one-result-or-many).

Rust code in actions controls its own allocations. For example, `Vec::new()` still uses `Global`. Use `Vec::new_in(allocator)` to create a new vector with the context handle. A user-defined semantic type can implement `rusty_lr::parser::allocation::TryBranchClone` for fallible copies on shared GLR branches. Ordinary `Clone` implementations, input iterators, formatting, locations and `Shared<T>` may allocate independently. The parser cannot recover from an allocator that aborts or panics.

<a name="advanced-glr-reduce-controls"></a>

<a name="inspecting-the-next-token"></a>

### Using a following token

If a value depends on the next token, bind that token in the enclosing production. For example, return the delimiter along with the preceding argument.

```rust
Item((char, char)) : arg=['a'-'z'] end=[',' ';'] { (arg, end) };
```

This consumes the delimiter once. Move the action to the rule that already consumes it. The parser uses lookahead to choose shifts and reductions internally. Actions have no implicit `lookahead` binding.

<a name="merge"></a>

## Merge actions

Use `%merge` when several parses of a nonterminal should produce one result. For example, a later name lookup might decide whether an identifier denotes a variable or a type. The parser can keep both interpretations in one value and build the surrounding expression once. The example below takes the argument from the [animated call](README.md#keeping-two-readings-in-one-subtree) and follows it with `;`.

```rust
%tokentype char;
%start Statement;
%merge Name {
    let mut choices = lhs;
    choices.extend(rhs);
    choices
};

Statement(Vec<&'static str>) : Name ';' { Name };
Name(Vec<&'static str>) : Variable { vec!["variable"] }
                       | TypeName { vec!["type"] };
Variable : 'x';
TypeName : 'x';
```

On `x;`, both reductions of `Name` cover the same token range and leave the same stack prefix below `Name`. The merge action receives two owned vectors. The `Statement` action runs once with the combined vector. The grammar still has a reduce/reduce conflict on `;`. [Diagnostic policies](#diagnostic-suppression) apply independently of merging.

Declare at most one `%merge` per nonterminal. For a nonterminal with a declared or inferred result type `T`, the action takes ownership of `lhs` and `rhs` and returns one `T`. For an untyped nonterminal use `%merge Name;` to combine equivalent alternatives without a value.

For instance, if `Expr` has a `cost` field, the following action keeps a cheaper interpretation.

```rust
%merge Expr {
    if lhs.cost <= rhs.cost { lhs } else { rhs }
};
```

`@$` and `@0` borrow the [location](#location-tracking) of the first participating branch. The parent receives that same location. Alternatives that differ only by [empty productions](#location-tracking) cover the same input span. A recovery symbol can supply its own span. Carry any additional per-alternative information in the merged value.

A merge action returns its result directly. Reject an invalid alternative in a [reduce action](#reduce-action-errors) before it reaches the merge.

### When merging happens

Before the next action, RustyLR searches pending alternatives for the same nonterminal, half-open token range and shared stack prefix. This includes zero-width reductions and reductions at EOF. Inner merges finish before their parents.

Unrelated alternatives keep their DFS positions. The merged result occupies the first participating position. If a later action rejects it, parsing continues with the remaining alternatives. The original participants cannot be retried separately.

The result is a binary fold of all `n` successful candidates, including duplicates. A singleton passes through unchanged. The fold has `n - 1` logical steps. No particular fold order or number of calls to user code is specified. The [result order guarantee](RUNTIME.md#result-order) still applies when splitting input for the same generated parser. Use an associative, commutative operation on the entire result when the result must be independent of order. Otherwise even a later action's decision to reject a branch can change when regenerating a parser.

Actions can have side effects during `parse()` and before `parse_all()` returns its iterator. Dropping that iterator skips only unexplored alternatives. Queries such as `can_feed` run no user actions.

If a branch consumes the current token normally, the parser discards failures for that token. [Panic-mode recovery](#panic-mode-error-recovery) starts only when every branch reaching the token fails syntactically.

With the `tree` feature, `Tree::Packed` contains every participating derivation even if the action chooses a single value.

### Recursive merge costs

Consider a grammar that counts the ways to group a sum.

```rust
%tokentype char;
%start Expr;
%allow shift_reduce_conflict('+');
%merge Expr { lhs + rhs };

Expr(usize)
    : left=Expr '+' right=Expr { left * right }
    | 'n' {{ 1 }}
    ;
```

On `n+n+n`, the two groupings `(n+n)+n` and `n+(n+n)` contribute one each, so `parse()` returns a count of two. On longer sums, even the first result can require exponentially many reduce actions. If you only need the first successful grouping, omit `%merge Expr` and let depth-first search backtrack on failure. Use [precedence](#operator-precedence) to choose a fixed grouping.

RustyLR emits one `recursive_merge` note per merge target when a rule of the form `Expr: Expr op Expr` can both shift its operator token and reduce that same rule in one parser state. The note flags a potential cost. It does not establish how much work a particular input requires or cover all forms of recursion.

Use `%allow recursive_merge(Expr);` to suppress the note for this target, or `%allow recursive_merge;` for all targets. Suppression of [conflict reports](example/diagnostics/README.md) is independent. The note never triggers `%deny conflicts;` or `%deny ambiguity;`.

<a name="counting-action-calls"></a>

#### Comparing groupings

Run the [grouping example](rusty_lr/examples/groupings.rs) to compare three policies on the same sums.

```sh
cargo run -q -p rusty_lr --features derive --example groupings
```

For `n+n+n`, plain enumeration yields `[1, 1]`, merging yields `[2]` and left associativity yields `[1]`. When combining two expressions, each grouping of the left operand pairs with every grouping of the right operand. The reduce action multiplies the counts. The merge action adds the counts of alternatives. This calculation is independent of how many times an action executes.

## Variable substitution

RustyLR expands `$name` in Rust fragments inside the grammar, including directive arguments, token patterns, nonterminal types and actions. For example, `Expr` in an action is a matched value, while `$Expr` expands to the declared Rust type.

| Variable | Expansion | Default |
| --- | --- | --- |
| `$tokentype` | Input token type | Required |
| `$allocator` | [Context allocator type](#allocator-type-optional) | `Global` |
| `$location` | Location type | `rusty_lr::DefaultLocation` |
| `$error` or `$errortype` | Reduce action error type | `rusty_lr::DefaultReduceActionError` |
| `$moduleprefix` | Runtime crate path | `::rusty_lr` |
| `$Expr` | Declared type of nonterminal `Expr` | |
| `$number` | Match pattern of terminal `number` | |

### Extracting terminal values

Give the field a name in the `%token` pattern to reuse it in an action.

```rust
%token number Token::Number(n);

Value(i32) : number {
    let $number = number else { unreachable!() };
    n
};
```

Here `$number` expands to `Token::Number(n)`. The plain `number` on the right holds the token that matched.

### Substitution errors

RustyLR leaves unknown `$name` references unchanged. For example, if you write `let $nubmer = number` in the action above, the `substitution_typo` warning points to `$nubmer` and suggests `$number`. In editors that support versioned edits, choose **Quick Fix** → **Replace `$nubmer` with `$number`** to change only that occurrence.

The language server marks the correction as preferred and keeps `%allow` as a manual choice. It skips the edit if whitespace or comments separate `$` from the name, if the change would create a substitution cycle or if it would make `%tokentype` depend on `$allocator`.

The warning requires at least three characters after `$` and exactly one matching substitution within one insertion, deletion, replacement or swap of adjacent characters. It skips `$crate`, macro definitions and invocations, repetition groups and attributes because those tokens may have their own meaning. Known substitutions still expand inside macros. Choose macro metavariable names that do not match a RustyLR substitution.

Use `%allow substitution_typo(nubmer);` to suppress that spelling throughout the grammar, or `%allow substitution_typo;` to suppress all such warnings. Suppressing the warning does not make invalid Rust compile.

`CircularDependency` means one definition depends on itself, possibly through other definitions. Break the cycle by writing a concrete type or pattern. `MaxSubstitutionDepthExceeded` means the chain exceeded 100 levels. Shorten the chain by expanding intermediate definitions directly.

## Locations and errors

| To do this | Use |
| --- | --- |
| Record where a match occurred | `%location` and `@` bindings |
| Reject one interpretation from Rust | `%error` and `return Err(...)` |
| Continue parsing after unexpected input | The reserved terminal `error` |

After success or failure, call `context.reset()` to start a new parse. Use [`context.try_reset()?`](RUNTIME.md#reusing-a-context) to propagate allocation failures. An active context keeps its prefix when you pass the remaining input to `parse()`.

Batch methods may read past the failing token. On the generated `ParseError`, use `input_index()` for its zero-based position, `term()` for the lookahead and `location()` for its span. EOF follows the last token. Allocation failures and invalid contexts have no failing position.

### Reporting failures

Match `Failure::Syntax(diagnostic)` and use `diagnostic.expected_tokens()` for terminal classes or `diagnostic.expected_token_str()` for their names. The diagnostic describes a real failure at the reported token or EOF, with its logical input index and location. Each entry in `branch_errors` retains its own reason, including the payload of any explicit `Err`. Optimizations and input batching can skip impossible paths. The position reported, the set of failed paths, their order and duplicate counts can therefore differ. A diagnostic need not describe the farthest failure or every possible failure. These freedoms do not permit losing a successful result or changing [recovery](#panic-mode-error-recovery).

For that diagnostic, the [expected classes](rusty_lr_core/src/parser/nondeterministic/error.rs) are the union of the classes viable on the reported `NoAction` stacks, in class order without duplicates. The computation simulates grammar transitions without executing user actions. It includes viable EOF and excludes the recovery symbol and unreachable fallback. `None` means there is no such stack. `Some(&[])` means there are stacks and no viable class. Changing which failures are reported can change the union. [Queries during parsing](RUNTIME.md#incremental-input) also account for viable checkpoints.

Use `error.kind()` to distinguish syntax errors, unexpected EOF, action rejections, mixed failures, invalid contexts and allocation failures. A [reduce action](#reduce-action-errors) can reject a branch even at EOF. Inspect `error.action_errors()` for every reported rejection in stored order, including duplicates.

When the action error implements `Display`, use [`Report`](rusty_lr_core/src/parser/report.rs) to show its message. For a command-line program, return `Result<(), Report<parser::ParseError>>` from `main` and propagate both allocation and parse failures with `?`.

To inspect an existing error, print `Report(&error)` with `{}` for a summary or `{:#}` for all reasons and parser states. The plain error also supports `Display` when the action error has no formatter, including `%error ();`.

### Location tracking

Use `%location std::ops::Range<usize>;` for byte spans. For character input, pass each character with the range of bytes it occupies in the original string.

```rust
let tokens = input.char_indices().map(|(start, ch)| (ch, start..start + ch.len_utf8()));
let value = context.parse_with_locations(tokens)?;
```

Use `parse_all_with_locations()` for all results. Both methods take `(token, location)` pairs and infer the EOF location. To specify it explicitly, pass the pairs to `feed_many_with_locations()` and finish with `accept_location(end..end)` or `accept_all_location(end..end)`.

In an action, `@left` gives the owned span of the pattern named `left` and `@1` gives the span of the first pattern. `@$` and `@0` are shared references to the location of the entire reduction. Use `@$.clone()` to store it in an AST. Return any adjusted span in the semantic value. For a rule like `A : 's';` used in `S : A 'x';`, the location in the action for `A` covers only `'s'`, even with optimization enabled.

```rust
Expr(i32) : left=Expr '+' right=Term {
    println!("Left operand {:?}, whole expression {:?}", @left, @$);
    left + right
};
```

A custom location type implements [`rusty_lr::Location`](rusty_lr_core/src/location.rs). Replace the former `new(stack, len)` method with two operations and regenerate any checked-in parsers.

- `left.join(&right)` combines adjacent spans in source order. For `A: x y z;`, either grouping must give the same location. A single child keeps its own span.
- `Location::empty_after(previous)` locates an empty production or inferred EOF. The built-in range uses the end of the previous span for both bounds, or the default position at the start of input. For example, an empty production between `2..4` and `7..8` gets `4..4`.

An empty production has a position of its own. A child derived entirely from empty productions contributes no extent to its parent. If all children are empty the parent stays at the same insertion point. This also applies to empty optionals and repetitions.

```rust
S($location): 'p' A { @A };
A: e=Empty 'x' { assert_eq!(@e, 2..2); };
Empty: ;
```

With `%location std::ops::Range<usize>;`, give `p` the span `1..2` and `x` the span `7..8`. The action for `A` sees `2..2` for `@e` and `&(7..8)` for `@$`. The parent receives `7..8`. Whitespace skipped by a lexer can produce a gap like this.

Every token supplied by the caller contributes, even a synthetic token at `5..5`. RustyLR tracks empty derivations separately, so custom locations need no width test. The [recovery symbol](#panic-mode-error-recovery) covers the input discarded by unwinding and skipping tokens. Until any input is discarded, `@error` gives the insertion point and the symbol contributes no extent to its parent.

For `A: error 'x';` after a token ending at `2`, let `x` start at `11` and end at `12`. Inserting `error` immediately before `x` gives `@error` the span `2..2` and `A` the span `11..12`. Skipping an unexpected token at `7..8` first gives `@error` the span `7..8` and `A` the span `7..12`.

#### Borrowing text from the source

The [scannerless example](rusty_lr/examples/zero_copy.rs) parses `title = "café 🦀"` into an `Assignment` whose two `&str` fields borrow the caller's input. Run it from the repository root with `cargo run -p rusty_lr --features derive --example zero_copy`.

```rust
%tokentype char;
%location std::ops::Range<usize>;
%start Assignment;

Assignment(($location, $location))
    : key=['a'-'z' '_']+! Gap '=' Gap '"' value=[^'"']*! '"' { (@key, @value) }
    ;
Gap: ' '*!;
```

The [`!` suffix](#discarding-values) discards the characters. The action returns the byte ranges `@key` and `@value`, each of type [`$location`](#variable-substitution). For `key=""`, the empty value spans `5..5`.

Pair each character with its byte range, then slice the same input. Calling `context.parse(input)` would give every character the default range `0..0` and leave both fields empty.

```rust
let tokens = input.char_indices().map(|(i, ch)| (ch, i..i + ch.len_utf8()));
let mut context = AssignmentContext::new();
let (key, value) = context.parse_with_locations(tokens)?;
let assignment = Assignment { key: &input[key], value: &input[value] };
```

The AST borrows only the source, so it can outlive the parser context. This avoids collecting characters or copying the matched text. The parser can still allocate space for stacks and backtracking.

For [incremental input](RUNTIME.md#incremental-input), add each chunk's starting byte offset to its local positions and retain the full source. A range covers everything between its endpoints, including any characters filtered out of the token stream. If you need transformed text such as an unescaped string, process the slice or build the value in an action.

<a name="error-type-optional"></a>

### Reduce action errors

`%error` (also spelled `%errortype`) sets the error type for Rust actions. The default is `rusty_lr::DefaultReduceActionError`.

```rust
%error &'static str;

Quotient(i32) : a=Term '/' b=Term {
    if b == 0 {
        return Err("division by zero");
    }
    a / b
};
```

Use `validate(value)?` or `return Err(...)` to reject a branch. An untyped action such as `{ validate(value) }` discards its final expression. Rust warns about the unused `Result`. A typed production can deliberately return a `Result` as its semantic value.

Returning `Err` rejects the current branch. Other actions, including a competing shift, remain available.

#### Showing the source of an error

Use [`SpannedError`](rusty_lr_core/src/parser/report.rs) to keep a location with each action error. Choose `@$` for the whole reduction or a named [location](#location-tracking) such as `@b` for one operand.

```rust
%location core::ops::Range<usize>;
%error rusty_lr::parser::SpannedError<&'static str>;

Quotient(i32) : a=Term '/' b=Term {
    if b == 0 {
        return Err(rusty_lr::parser::SpannedError::new(@b.clone(), "division by zero"));
    }
    a / b
};
```

For example, when an action rejects `256` after reading all three digits, `error.location()` can point to EOF at `3..3` while the action's `@$` covers `0..3`. Each item in `error.action_errors()` has its own `span` and `error`. A custom location type `L` can use `SpannedError<E, L>`.

Enable the `source` feature of `rusty_lr` to print a [source excerpt](rusty_lr_core/src/parser/source.rs). Supply UTF-8 byte ranges from the original input. Convert custom locations explicitly. A logical token index alone cannot locate a byte in the text.

```rust
use rusty_lr::parser::{Report, SpannedError};

if let Some(action) = error.action_errors().next() {
    eprintln!("{}", action.with_source("input", input).with_label("divisor must be nonzero"));
} else if let Some(span) = error.location() {
    let problem = SpannedError::new(span.clone(), Report(&error));
    eprintln!("{}", problem.with_source("input", input));
} else {
    eprintln!("{}", Report(&error));
}
```

This example selects the first rejection even in a mixed failure. Use [`Report`](#reporting-failures) for a summary across branches or when the source is unavailable.

### Panic-mode error recovery

Use the reserved terminal `error` to tell the parser where it can resume after a syntax error. Choose a recognizable boundary such as a closing brace or semicolon.

```rust
%%
%tokentype char;
%location std::ops::Range<usize>;
%start Block;

Block(Vec<$location>)
    : '{' 'a'* '}' { vec![] }
    | '{' error '}' { vec![@error] }
    ;
```

Feed `{a??}` with one byte per span. The first `?` is unexpected. The parser unwinds to the opening brace, shifts `error` in place of the discarded `a` and tries the same `?` again. Neither `?` can follow `error`, so each `feed_location` call absorbs its token into the error span and returns `Ok(())`. The closing `}` lets parsing resume. The action returns `vec![1..4]`.

Recovery can pop a partially built subtree. Any diagnostics stored solely in that subtree disappear with its value. For example, the [JSON parser](example/json/src/parser.rustylr) returns both spans for `[{?},{?}]` because both objects survive. For `{"a":{?},?}` the outer recovery discards the inner object, so only the outer span `1..10` remains.

`error` carries a location but no semantic value. Recovery starts only when all branches reaching a token fail with `NoAction`. If the parser finds no recovery point, it returns a parse error. You can include `error` in a precedence declaration if a recovery production introduces a shift/reduce conflict.

## Resolving conflicts

A shift reads another token. A reduction finishes a production. Use operator precedence to choose between a shift and a reduction, or rule priority to choose between reductions. Unresolved choices remain available to [the parser](README.md#understanding-a-conflict).

### Operator precedence

Declare levels from lowest to highest. Symbols on the same line share a level.

```rust
%left '+' '-';
%left '*' '/';
%right '^';
%precedence UnaryMinus;
```

A production takes the precedence of its rightmost terminal with a declared level. RustyLR compares this level to the lookahead's level. Higher lookahead precedence favors shifting. Higher production precedence favors reducing. If either level is missing, precedence alone cannot settle the conflict.

At equal precedence, the declaration determines what happens.

| Declaration | Decision | Example |
| --- | --- | --- |
| `%left` | Reduce | `a-b-c` groups as `(a-b)-c` |
| `%right` | Shift | `a^b^c` groups as `a^(b^c)` |
| `%precedence` | Leave the choice unresolved | The level has no associativity |

If both actions survive a tie, `%deny conflicts;` requires you to resolve the conflict or allow it explicitly.

RustyLR reports `unused_precedence` once per declaration whose level never participates in a shift/reduce comparison. For example, `%left '+';` has no comparison in `Sum: 'n' '+' 'n';`. In `Sum: Sum '+' Sum | 'n';`, the second `+` in `n+n+n` requires a decision. A comparison counts even if a tie remains unresolved or the report is hidden.

The check covers a whole level. If either member of `%left '+' '-';` participates, the level is used. Target either member with `%allow unused_precedence('+');` to silence the warning for that declaration. Check for [explicit references](#explicit-precedence-prec) before removing a declaration.

Two more checks apply when the level participates in a comparison.

- `unused_precedence_symbol` points to an individual member that never participates. With `%left '+' '-';` and `Sum: Sum '+' Sum | '-' 'n' | 'n';`, only `'+'` needs a level. Use `%left '+';` or suppress the warning for `'-'` with `%allow unused_precedence_symbol('-');`.
- `unused_associativity` means the level never breaks a tie. For example, if a unary operator only competes with lower levels, you can change `%right UnaryMinus;` to `%precedence UnaryMinus;`. A future tie will then remain unresolved.

The [calculator](example/calculator_u8/src/parser.rustylr) gives `*` higher precedence than `+`. The CLI shows why the parser shifts `*` before reducing the addition, then compares the two groupings.

![Terminal output comparing the selected shift with the discarded reduction for addition followed by multiplication](images/precedence.svg)

### Explicit precedence (`%prec`)

Override one alternative's level with `%prec`. A name used only for precedence needs no corresponding input token. With the declarations above, unary minus binds more tightly than exponentiation.

```rust
Expr
    : Expr '-' Expr
    | Expr '^' Expr
    | '-' Expr %prec UnaryMinus
    | 'n'
    ;
```

Adding `%prec UnaryMinus` to the `'n'` alternative above would trigger `unused_prec_override`. No shift competes with that reduction. The check counts any comparison involving an expanded form of the alternative. If the whole level or member is unused, RustyLR reports the declaration once instead.

### Rule priority

`%dprec` assigns an integer priority to a production. If multiple reductions compete, RustyLR keeps only those with the highest priority. The default is `0`. A tie can still cause a conflict.

```rust
S: Keyword | Name;
Keyword: 'x' %dprec 2;
Name:    'x' %dprec 1;
```

Both reductions match `x` at EOF. Here only `Keyword` survives. Unlike [greedy and lazy quantifiers](#greedy-and-lazy-quantifiers), priority removes the lower-ranked alternative during generation.

### How ties are explored

The parser makes each choice at the current state and input token. After precedence and priority have removed alternatives, [greedy and lazy preferences](#greedy-and-lazy-quantifiers) apply. With no preference, it tries reductions before shifting. Among tied reductions, the current builder uses production order in the generated grammar.

```rust
S(char) : 'x' 'y' { 'X' } | A 'y' { 'B' } | 'x' 'y' { 'Y' };
A : 'x'!;
```

With `%optimize none;` on `xy`, reducing `'x'` to `A` leads to `'B'` first. Shifting `'y'` instead leaves two competing reductions, which yield `'X'` then `'Y'`. The first and third alternatives share that shift. Similarly, with `S : A | B;` and both `A` and `B` matching `'x'`, the reductions for `A` and `B` compete before either alternative of `S` can reduce. In `E : E '&' E | 't';` the default reduction tries `(t&t)&t` before `t&(t&t)`.

These examples describe the current search. [Result order](RUNTIME.md#result-order) is reproducible for the same generated parser. Inlining and other rewrites can change the order of ties across builds. Use explicit precedence for a required grouping or select from `parse_all()`.

## Diagnostic suppression

Use `%deny` to make selected conflicts fail generation. Use `%allow` to suppress a diagnostic or make an exception. These directives leave parser actions and exploration order unchanged.

| Directive | Effect |
| --- | --- |
| `%deny conflicts;` | Reject all visible unresolved conflicts, including greedy and lazy choices and those that more input could settle. |
| `%deny ambiguity;` | Reject confirmed ambiguities. The [search has limits](example/diagnostics/README.md#reading-conflict-diagnostics), so a successful check cannot guarantee an unambiguous grammar. |
| `%allow name;` | Suppress every occurrence of a diagnostic. |
| `%allow name(target);` | Suppress the diagnostic wherever the target matches. |

RustyLR applies `%allow` before `%deny` regardless of declaration order. If both deny policies appear, `%deny conflicts;` takes precedence. Hiding reports with `--no-conflict` still enforces these policies.

```rust
%%
%tokentype char;
%start E;
%deny conflicts;
%allow shift_reduce_conflict('+');

E: E '+' E | 'n';
```

This exception covers **every** shift/reduce conflict on `'+'`. Check [the report](example/diagnostics/README.md#conflict-severity-and-suppression) before applying a suggestion from the CLI or editor.

If you add `%left '+';`, precedence settles the conflict. The `unused_conflict_allow` warning then points to the obsolete exception. RustyLR checks each targeted shift/reduce or reduce/reduce exception against the unresolved conflicts of the LR table, even when reports are hidden. A single match in the target set suffices. A blanket allowance has no target to check. To keep a preventive exception, use `%allow unused_conflict_allow(shift_reduce_conflict);` or `%allow unused_conflict_allow(reduce_reduce_conflict);` for that kind.

### Suppressing a diagnostic

Targets can be names, literals, ranges or sets. Use a bare `$` for EOF and `'$'` for a literal dollar sign. A complement such as `[^num]` targets `<Others>` when `num` is the only declared token.

```rust
%allow nonterm_unreachable(UnusedRule);
%allow unused_terminals(['a'-'z' '+']);
%allow terminals_merged(b'0'-b'9');
%allow reduce_reduce_conflict($);
```

### Valid diagnostic names

Unknown names are generation errors.

| Name | Meaning |
| --- | --- |
| `nonterm_unreachable` | No start symbol can reach this nonterminal. |
| `nonterm_unproductive` | The nonterminal cannot derive a finite token sequence. An unproductive start is always an error. |
| `deprecated_directive` | The generator ignores an obsolete directive. |
| `list_allocator` | A [forwarded list](#repetition-and-lists) uses the context allocator. Target its declaration with `%allow list_allocator(Word);`. |
| `ambiguous_repetition` | A [single count](#counted-repetition) could also be a numeric action. Target the enclosing nonterminal with `%allow ambiguous_repetition(Color);`. |
| `binding_shadow` | An alternative repeats an explicit [binding name](#named-variables). Target the enclosing nonterminal. |
| `ambiguous_binding` | An action reads a repeated [name](#named-variables) with at least one implicit binding. Target the enclosing nonterminal. |
| `unused_binding` | An explicit [binding](#named-variables) goes unused. Target the enclosing nonterminal. |
| `valueless_reference` | A positional reference reads a nonterminal without a [result type](#result-types). Target the enclosing nonterminal. |
| `empty_terminal_set` | No input token matches the [set](#terminal-sets). Target the enclosing nonterminal. |
| `mixed_case_range` | An ASCII [range](#terminal-sets) spans uppercase letters, punctuation and lowercase letters. Target the enclosing nonterminal. |
| `overlapping_set_items` | Two [set entries](#terminal-sets) share a terminal. Target the enclosing nonterminal. |
| `empty_alternative` | A bare [empty alternative](#production-rules) appears between two separators. Target the enclosing nonterminal. |
| `nullable_list_item` | A [one-or-more separated list](#repetition-and-lists) can match empty input. Target the enclosing nonterminal. |
| `unused_precedence` | No shift/reduce comparison used this [precedence level](#operator-precedence). Target any member of the declaration. |
| `unused_precedence_symbol` | No comparison used this member of a used [precedence level](#operator-precedence). Target the member. |
| `unused_associativity` | No tie used the declared [associativity](#operator-precedence). Target any member of the declaration. |
| `unused_prec_override` | No comparison used this [explicit precedence](#explicit-precedence-prec). Target the enclosing nonterminal. |
| `unused_conflict_allow` | A targeted [exception](#diagnostic-suppression) matches no conflict. Target the conflict kind. |
| `substitution_typo` | An unresolved [substitution](#substitution-errors) has one close match. Target the unknown name without `$`. |
| `unused_nonterm_data` | The grammar never uses a nonterminal's declared value. |
| `unused_terminals` | A declared terminal goes unused. |
| `terminals_merged` | The generator combined terminals into a class. |
| `redundant_rule_removed` | Terminal merging made a production redundant. |
| `unit_production_eliminated` | The generator replaced a production that forwards a single nonterminal. |
| `recursive_merge` | A [recursive merge](#recursive-merge-costs) may explore many groupings before the first result. |
| `optional_expanded` | The generator expanded an optional pattern to avoid a reduction cycle. |
| `shift_reduce_conflict_resolved` | Precedence settled a shift/reduce conflict. |
| `reduce_reduce_conflict_resolved` | Priority settled a reduce/reduce conflict. |
| `shift_reduce_conflict` | A shift and a reduction remain available on the same token. |
| `reduce_reduce_conflict` | Multiple reductions remain available on the same token. |

## Parser generation and storage

### Optimization levels

Use `%optimize speed;` to allow larger generated parsers. The default is `balanced`. Use `size` to favor sparse tables under automatic layout selection. An explicit layout still takes precedence. The build script setting `Builder::new().optimization(Optimization::Speed)` and the CLI flag `--optimize speed` override the grammar setting. Inline macros use the grammar setting directly.

```rustylr
%optimize speed;
%tokentype char;
%start Word;
Word: 'a'+;
```

Use `%optimize none;` when debugging the grammar or inspecting states. It disables grammar and table optimizations such as terminal merging, unit production elimination, state minimization and shift compression. Required checks and rewrites to prevent non-consuming cycles still run.

The [static path check](verification/Uniqueness.md) compares an optimized build with `none` for the same grammar and conflict policy. It requires at most one accepting path per start and complete input.

A unit production such as `A: B;` can separate two decisions. RustyLR keeps the reduction when inlining could make other rules compete under [rule priority](#rule-priority). A user action can move into the parent only when the parent reduces immediately, so a later symbol or error recovery cannot run first. The [location](#location-tracking) of a single child is preserved even when the reduction is eliminated. A forwarded nonterminal can disappear from the generated `NonTerminals` enum and tree snapshots. Removing unused stack fields can also change whether a context implements `Send` or `Sync`.

Terminal merging keeps alternatives separate when choosing one representative could reverse the order of competing reductions.

A rule that cannot finish can still win a conflict in its prefix. When reachable rules have precedence or positive `%dprec`, RustyLR skips productivity pruning. This can retain more states, but keeps a losing action from becoming available. See the [priority example](verification/Grammar.md#syntax-recognition).

**Unreleased.** Optimized parsers can share states with different lookahead sets for the same reduction. During generation RustyLR checks each extra reduction against the possible caller stacks. In every context where the reduction was absent, the added path must fail before shifting the current token. A failed check splits the candidate group so other states can still share a row.

Eager parsers keep distinct actions on real input tokens. They can share rows that differ only at EOF. Other lookaheads can differ when the parser already plans the token for conflict search or error recovery. Sharing never adds a runtime validation step or reads another input token. The optimizer skips this pass for `%merge` and keeps the original rows when it cannot verify a saving.

State numbers can change. As with [other optimizations](#discarding-values), a parser can skip actions on a path that cannot succeed. The [verification guide](verification/README.md#lookahead-merging) describes the checks and their limits.

**Unreleased.** With automatic layout, `balanced` and `speed` can use a counter for a [bounded repetition](#counted-repetition) such as `[b'0'-b'9']{2,128}` before a delimiter. The parser checks the bounds as it reads the input. It can still return the matched tokens in order. [Selection and verification](verification/Encoding.md#counted-repetitions) cover the conditions for sharing a loop and the cases that keep ordinary LR states.

Use [`--explain-optimization`](rusty_lr_executable/README.md#explain-optimization-decisions) to see which tables and list representations the generator chose and why. The CLI flag [`--no-optimization`](rusty_lr_executable/README.md#options) only hides optimization reports.

### Memory use for repetitions

RustyLR can keep the parser stack space for a list constant as the list grows. This works for discarded terminals such as `'a'!+` and for some nonterminals. For example, given `Item: '(' 'a' ')';`, the parser can add each completed item to the list immediately in `Item+`, `Item*` or `$sep(Item, ',', +)`.

To switch to left recursion, RustyLR needs action-free list rules with at most one terminal as a separator. An item can run an action, but it must consume input and leave no stored value. Even `Item!+` may need to keep a typed value on the stack if another production uses it.

The generator checks for competing actions, precedence decisions and recovery points before and after changing the recursion. Regrouping preserves source order and relies on the [associativity of location joins](#location-tracking).

When a list reduction immediately follows an item reduction, RustyLR can combine the two. This works even when `Item+` collects values into a vector. The item action runs first. If a checkpoint separates the item from the list or its separator, the parser runs both reductions separately.

Both optimizations are disabled with [`%optimize none;`](#optimization-levels). Retaining a vector still takes space proportional to the number of items, and the `tree` feature retains every terminal even if the internal grouping changes.

A private left-recursive repetition can also avoid allocating a vector when all consumers of the shared pattern agree. For example, the following action only needs counts. It can read each list several times, test a condition, return an error or use a [location](#location-tracking). These expressions stay at the consuming reduction.

```rustylr
Parts(_): left='a'* ',' right='b'+ {
    (left.len(), right.len(), left.is_empty())
};
```

The generator recognizes direct `len()` and `is_empty()` calls on eligible lists of primitive values or tokens. It keeps a vector if any consumer needs its elements, mutates it, inspects its capacity, captures it in a closure or uses it through a macro. An optional list can use `map_or` with a literal fallback, as in `xs.map_or(true, |v| v.is_empty())`.

The generated code asks Rust whether the item implements `Copy` and whether the method calls borrow the vector. When either check fails, the parser retains the vector. This preserves non-`Copy` tokens and user-defined methods that consume `self`. A generic trait method can require more type information than the check sees, for example when another function determines its result type. Use an explicit trait call or `%optimize none;` for that method. Write `Vec::len(&xs)` to request the standard vector method explicitly.

With `%tokentype u8;` and a `Digit(u8)` production, RustyLR can keep a running value for either of these actions in separate grammars.

```rustylr
Width(usize): ds=Digit+ { ds.len() };
```

```rustylr
Number(u64): ds=Digit+ {
    ds.into_iter().fold(0u64, |n, d| n.wrapping_mul(10).wrapping_add(d as u64))
};
```

A fold can be the entire action or the initializer of a local binding. The list must have no other uses. A final cast is allowed. For example, the following action sums digits as they are parsed and adds a constant when the production reduces.

```rustylr
Score(u8): ds=Digit* {
    let sum = ds.into_iter().fold(0u8, |a, d| a.wrapping_add(d));
    sum.wrapping_add(10)
};
```

The closure may use only its arguments, integer literals, integer casts and wrapping addition, subtraction or multiplication. Use an explicitly suffixed integer seed. When the whole action sums values of the same integer type with wrapping addition, the seed can also come from another nonterminal of that type. An optional nonterminal also works with an integer literal as the fallback, as in `ds.into_iter().fold(initial.unwrap_or(0), |a, d| a.wrapping_add(d))`. RustyLR can accumulate from zero and add the seed at the end, even when different productions use different seeds. For a nonempty list, the first item can serve directly as the running sum.

```rustylr
Score(u8): initial=Base ds=Digit* {
    ds.into_iter().fold(initial, |a, d| a.wrapping_add(d))
};
Base(u8): b'+' {{ 10 }};
```

A grouped list inside `?` can also use a count or fold inside `map_or` with an integer literal fallback. In this example, missing parentheses produce 9, empty parentheses produce 0 and a nonempty list produces its sum modulo 256.

```rustylr
Score(u8): ds=(b'('! $sep(Digit, b',', *) b')'!)? b';' {
    ds.map_or(9u8, |xs| xs.into_iter().fold(0u8, |a, d| a.wrapping_add(d)))
};
```

Empty lists produce the seed. The fold preserves item order, [observable action effects](#discarding-values) and [source spans](#location-tracking). RustyLR keeps the vector for other uses, including actions that return it or capture other values in the fold closure. Both count and fold storage are disabled by `%optimize none;` and `%merge`.

### Memory optimization with `box`

The ordinary semantic stack stores an enum. Every slot must accommodate its largest variant, even when the slot holds a smaller value or is empty. Use `box` to store a large token or nonterminal value on the heap.

```rust
%tokentype box Token;
Expr(box AstNode) : Atom;
```

RustyLR handles boxing and unboxing. Pass an iterator of `Token` values to `parse()` and use `AstNode` directly in actions. Each new box for a nonzero-sized value allocates through the [context allocator](#allocator-type-optional). Copying a boxed value for a branch can allocate again and copy its contents. The modifier leaves allocations in your own Rust code under your control.

[Measure the slot and its variants](RUNTIME.md#measure-semantic-values) before and after adding `box`. Another large variant can keep the slot just as wide. Check representative inputs for the effect on memory use and parsing time.
