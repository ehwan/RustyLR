
// ================================User Codes Begin================================
use crate::tokens::LangToken;

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 36
# of states: 98

0: Program -> Item+
1: Item -> create or_kw replace table ident lparen $sep(Column, comma, +) rparen semi
2: Item -> drop_kw if_kw exists view ident semi
3: Item -> Attr+ pub_kw async_kw unsafe_kw fn_kw ident lparen $sep(Param, comma, *) rparen (arrow, ty)? Block
4: Item -> pub_kw? async_kw? unsafe_kw? fn_kw ident lparen $sep(Param, comma, *) rparen (arrow, ty)? Block
5: Attr -> hash lbracket ident rbracket
6: Column -> ident colon ty
7: Param -> ident colon ty
8: Block -> lbrace Stmt* rbrace
9: Stmt -> let_kw mut_kw? ident (colon, ty)? eq Expr semi
10: Stmt -> return_kw Expr? semi
11: Stmt -> if_kw Expr Block (else_kw, Block)?
12: Stmt -> Expr semi
13: Stmt -> Block
14: Expr -> Expr plus Expr
15: Expr -> Expr minus Expr
16: Expr -> Expr star Expr
17: Expr -> Expr slash Expr
18: Expr -> ident lparen $sep(Expr, comma, *) rparen
19: Expr -> ident
20: Expr -> int_lit
21: Expr -> lparen Expr rparen
22: Item+ -> Item
23: Item+ -> Item+ Item
24: Item+ -> Item+
25: $sep(Column, comma, +) -> Column
26: $sep(Column, comma, +) -> $sep(Column, comma, +) comma Column
27: $sep(Column, comma, +) -> $sep(Column, comma, +)
28: Attr+ -> Attr
29: Attr+ -> Attr+ Attr
30: Attr+ -> Attr+
31: $sep(Param, comma, +) -> Param
32: $sep(Param, comma, +) -> $sep(Param, comma, +) comma Param
33: $sep(Param, comma, *) -> $sep(Param, comma, +)
34: $sep(Param, comma, *) ->
35: (arrow, ty) -> arrow ty
36: (arrow, ty)? -> (arrow, ty)
37: (arrow, ty)? ->
38: pub_kw? -> pub_kw
39: pub_kw? ->
40: async_kw? -> async_kw
41: async_kw? ->
42: unsafe_kw? -> unsafe_kw
43: unsafe_kw? ->
44: Stmt+ -> Stmt
45: Stmt+ -> Stmt+ Stmt
46: Stmt* -> Stmt+
47: Stmt* ->
48: mut_kw? -> mut_kw
49: mut_kw? ->
50: (colon, ty) -> colon ty
51: (colon, ty)? -> (colon, ty)
52: (colon, ty)? ->
53: Expr? -> Expr
54: Expr? ->
55: (else_kw, Block) -> else_kw Block
56: (else_kw, Block)? -> (else_kw, Block)
57: (else_kw, Block)? ->
58: $sep(Expr, comma, +) -> Expr
59: $sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
60: $sep(Expr, comma, *) -> $sep(Expr, comma, +)
61: $sep(Expr, comma, *) ->
62: Augmented -> VirtualStart(0) Program eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
/**Parse `Program` from an iterator of `LangToken` tokens.

`ProgramContext::new(()).parse(input)` returns the first successful `(value, userdata)` pair or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `u64`
- **User data** `()`
- **Location** `::rusty_lr::DefaultLocation`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. If the user data implements `Default`, `default()` also works. `new_in((), allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
#[allow(non_camel_case_types, dead_code)]
pub type ProgramContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ProgramDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
///Depth-first context for [`ProgramContext`]. The allocator can be a borrowed handle.
pub type ProgramDfsContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    __Data<__RustyLRAllocator>,
    ProgramExtracter,
    u8,
    1usize,
    {
        <Data as ::rusty_lr::parser::semantic_value::SemanticValue>::HAS_LIST_FOLDS
            as usize
    },
>;
#[allow(non_camel_case_types, dead_code)]
pub type Rule = ::rusty_lr::production::Production<TerminalClasses, NonTerminals>;
#[allow(non_camel_case_types, dead_code)]
/// A parsing failure, either `Failure::Syntax` with [`SyntaxError`] diagnostics or `Failure::Allocation`.
///
/// Use `kind()` to classify the failure and `as_syntax()` to borrow the diagnostics.
/// `input_index()` gives the zero-based token index. For allocation failures and
/// invalid contexts, `input_index()`, `location()` and `term()` all return `None`.
///
/// Check each `parse_all` item for a late allocation failure.
/// Call `reset(data)` before reusing the context.
pub type ParseError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::Failure<
    SyntaxError<__RustyLRAllocator>,
>;
#[allow(unused_imports)]
use ::rusty_lr::parser::allocation::PushValue as _;
#[allow(dead_code)]
/**Diagnostics carried by `Failure::Syntax` in [`ParseError`].

At a failing position, `term()` identifies the `LangToken` token or EOF. `location()` borrows the location of type `::rusty_lr::DefaultLocation`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr::DefaultReduceActionError`. Each entry in `branch_errors` owns user data of type `()`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    LangToken,
    ::rusty_lr::DefaultLocation,
    ::rusty_lr::DefaultReduceActionError,
    (),
    TerminalClasses,
    __RustyLRAllocator,
>;
/// A enum that represents terminal classes
#[allow(non_camel_case_types, dead_code)]
#[derive(
    Clone,
    Copy,
    ::core::hash::Hash,
    ::core::cmp::PartialEq,
    ::core::cmp::Eq,
    ::core::cmp::PartialOrd,
    ::core::cmp::Ord
)]
#[repr(usize)]
pub enum TerminalClasses {
    create,
    or_kw,
    replace,
    table,
    drop_kw,
    if_kw,
    exists,
    view,
    pub_kw,
    async_kw,
    unsafe_kw,
    fn_kw,
    let_kw,
    mut_kw,
    return_kw,
    else_kw,
    ident,
    int_lit,
    ty,
    lparen,
    rparen,
    lbrace,
    rbrace,
    lbracket,
    rbracket,
    comma,
    semi,
    colon,
    arrow,
    eq,
    plus,
    minus,
    star,
    slash,
    hash,
    __rustylr_other_terminals,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 39usize, "Terminal class index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::rusty_lr::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = LangToken;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::create => "create",
            TerminalClasses::or_kw => "or_kw",
            TerminalClasses::replace => "replace",
            TerminalClasses::table => "table",
            TerminalClasses::drop_kw => "drop_kw",
            TerminalClasses::if_kw => "if_kw",
            TerminalClasses::exists => "exists",
            TerminalClasses::view => "view",
            TerminalClasses::pub_kw => "pub_kw",
            TerminalClasses::async_kw => "async_kw",
            TerminalClasses::unsafe_kw => "unsafe_kw",
            TerminalClasses::fn_kw => "fn_kw",
            TerminalClasses::let_kw => "let_kw",
            TerminalClasses::mut_kw => "mut_kw",
            TerminalClasses::return_kw => "return_kw",
            TerminalClasses::else_kw => "else_kw",
            TerminalClasses::ident => "ident",
            TerminalClasses::int_lit => "int_lit",
            TerminalClasses::ty => "ty",
            TerminalClasses::lparen => "lparen",
            TerminalClasses::rparen => "rparen",
            TerminalClasses::lbrace => "lbrace",
            TerminalClasses::rbrace => "rbrace",
            TerminalClasses::lbracket => "lbracket",
            TerminalClasses::rbracket => "rbracket",
            TerminalClasses::comma => "comma",
            TerminalClasses::semi => "semi",
            TerminalClasses::colon => "colon",
            TerminalClasses::arrow => "arrow",
            TerminalClasses::eq => "eq",
            TerminalClasses::plus => "plus",
            TerminalClasses::minus => "minus",
            TerminalClasses::star => "star",
            TerminalClasses::slash => "slash",
            TerminalClasses::hash => "hash",
            TerminalClasses::__rustylr_other_terminals => "<Others>",
            TerminalClasses::error => "error",
            TerminalClasses::eof => "eof",
            TerminalClasses::VirtualStart0 => "virtual_start",
        }
    }
    #[inline]
    fn to_usize(&self) -> usize {
        *self as usize
    }
    #[inline]
    fn from_term(terminal: &Self::Term) -> Self {
        #[allow(unreachable_patterns, unused_variables)]
        match terminal {
            LangToken::Create => TerminalClasses::create,
            LangToken::Or => TerminalClasses::or_kw,
            LangToken::Replace => TerminalClasses::replace,
            LangToken::Table => TerminalClasses::table,
            LangToken::Drop => TerminalClasses::drop_kw,
            LangToken::If => TerminalClasses::if_kw,
            LangToken::Exists => TerminalClasses::exists,
            LangToken::View => TerminalClasses::view,
            LangToken::Pub => TerminalClasses::pub_kw,
            LangToken::Async => TerminalClasses::async_kw,
            LangToken::Unsafe => TerminalClasses::unsafe_kw,
            LangToken::Fn => TerminalClasses::fn_kw,
            LangToken::Let => TerminalClasses::let_kw,
            LangToken::Mut => TerminalClasses::mut_kw,
            LangToken::Return => TerminalClasses::return_kw,
            LangToken::Else => TerminalClasses::else_kw,
            LangToken::Ident(_) => TerminalClasses::ident,
            LangToken::Int(_) => TerminalClasses::int_lit,
            LangToken::TypeName(_) => TerminalClasses::ty,
            LangToken::LParen => TerminalClasses::lparen,
            LangToken::RParen => TerminalClasses::rparen,
            LangToken::LBrace => TerminalClasses::lbrace,
            LangToken::RBrace => TerminalClasses::rbrace,
            LangToken::LBracket => TerminalClasses::lbracket,
            LangToken::RBracket => TerminalClasses::rbracket,
            LangToken::Comma => TerminalClasses::comma,
            LangToken::Semi => TerminalClasses::semi,
            LangToken::Colon => TerminalClasses::colon,
            LangToken::Arrow => TerminalClasses::arrow,
            LangToken::Eq => TerminalClasses::eq,
            LangToken::Plus => TerminalClasses::plus,
            LangToken::Minus => TerminalClasses::minus,
            LangToken::Star => TerminalClasses::star,
            LangToken::Slash => TerminalClasses::slash,
            LangToken::Hash => TerminalClasses::hash,
            _ => TerminalClasses::__rustylr_other_terminals,
        }
    }
    fn from_virtual_start(branch_idx: u32) -> Self {
        match branch_idx {
            0u32 => Self::VirtualStart0,
            _ => panic!("Invalid virtual start branch index: {}", branch_idx),
        }
    }
}
impl ::core::fmt::Display for TerminalClasses {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
impl ::core::fmt::Debug for TerminalClasses {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
/// An enum that represents non-terminal symbols
#[allow(non_camel_case_types, dead_code)]
#[derive(
    Clone,
    Copy,
    ::core::hash::Hash,
    ::core::cmp::PartialEq,
    ::core::cmp::Eq,
    ::core::cmp::PartialOrd,
    ::core::cmp::Ord
)]
#[repr(usize)]
pub enum NonTerminals {
    Program,
    Item,
    Attr,
    Column,
    Param,
    Block,
    Stmt,
    Expr,
    _ItemPlusInner8,
    _ItemPlus9,
    _ColumnSepPlusInner10,
    _ColumnSepPlus11,
    _AttrPlusInner12,
    _AttrPlus13,
    _ParamSepPlusInner14,
    _ParamSepStar15,
    _Group16,
    __Group16Question17,
    _pub_kwQuestion18,
    _async_kwQuestion19,
    _unsafe_kwQuestion20,
    _StmtPlusInner21,
    _StmtStar22,
    _mut_kwQuestion23,
    _Group24,
    __Group24Question25,
    _ExprQuestion26,
    _Group27,
    __Group27Question28,
    _ExprSepPlusInner29,
    _ExprSepStar30,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 32usize, "Non-terminal index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::core::fmt::Display for NonTerminals {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl ::core::fmt::Debug for NonTerminals {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl ::rusty_lr::parser::nonterminal::NonTerminal for NonTerminals {
    fn as_str(&self) -> &'static str {
        match self {
            NonTerminals::Program => "Program",
            NonTerminals::Item => "Item",
            NonTerminals::Attr => "Attr",
            NonTerminals::Column => "Column",
            NonTerminals::Param => "Param",
            NonTerminals::Block => "Block",
            NonTerminals::Stmt => "Stmt",
            NonTerminals::Expr => "Expr",
            NonTerminals::_ItemPlusInner8 => "Item+",
            NonTerminals::_ItemPlus9 => "Item+",
            NonTerminals::_ColumnSepPlusInner10 => "$sep(Column, comma, +)",
            NonTerminals::_ColumnSepPlus11 => "$sep(Column, comma, +)",
            NonTerminals::_AttrPlusInner12 => "Attr+",
            NonTerminals::_AttrPlus13 => "Attr+",
            NonTerminals::_ParamSepPlusInner14 => "$sep(Param, comma, +)",
            NonTerminals::_ParamSepStar15 => "$sep(Param, comma, *)",
            NonTerminals::_Group16 => "(arrow, ty)",
            NonTerminals::__Group16Question17 => "(arrow, ty)?",
            NonTerminals::_pub_kwQuestion18 => "pub_kw?",
            NonTerminals::_async_kwQuestion19 => "async_kw?",
            NonTerminals::_unsafe_kwQuestion20 => "unsafe_kw?",
            NonTerminals::_StmtPlusInner21 => "Stmt+",
            NonTerminals::_StmtStar22 => "Stmt*",
            NonTerminals::_mut_kwQuestion23 => "mut_kw?",
            NonTerminals::_Group24 => "(colon, ty)",
            NonTerminals::__Group24Question25 => "(colon, ty)?",
            NonTerminals::_ExprQuestion26 => "Expr?",
            NonTerminals::_Group27 => "(else_kw, Block)",
            NonTerminals::__Group27Question28 => "(else_kw, Block)?",
            NonTerminals::_ExprSepPlusInner29 => "$sep(Expr, comma, +)",
            NonTerminals::_ExprSepStar30 => "$sep(Expr, comma, *)",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Program => None,
            NonTerminals::Item => None,
            NonTerminals::Attr => None,
            NonTerminals::Column => None,
            NonTerminals::Param => None,
            NonTerminals::Block => None,
            NonTerminals::Stmt => None,
            NonTerminals::Expr => None,
            NonTerminals::_ItemPlusInner8 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ItemPlus9 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_ColumnSepPlusInner10 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ColumnSepPlus11 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_AttrPlusInner12 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_AttrPlus13 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_ParamSepPlusInner14 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ParamSepStar15 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group16 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group16Question17 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_pub_kwQuestion18 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_async_kwQuestion19 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_unsafe_kwQuestion20 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_StmtPlusInner21 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_StmtStar22 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_mut_kwQuestion23 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group24 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group24Question25 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ExprQuestion26 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group27 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group27Question28 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ExprSepPlusInner29 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ExprSepStar30 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::Augmented => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Augmented)
            }
        }
    }
    fn to_usize(&self) -> usize {
        *self as usize
    }
}
/// enum for each non-terminal and terminal symbol, that actually hold data
#[rustfmt::skip]
#[allow(unused_braces, unused_parens, non_snake_case, non_camel_case_types)]
#[doc(hidden)]
#[derive(Clone)]
pub enum __RustyLRData<
    __RustyLRAllocator,
    __RustyLRData0,
    __RustyLRData1,
    __RustyLRData2,
    __RustyLRData3,
> {
    __Allocator(
        ::core::convert::Infallible,
        ::core::marker::PhantomData<__RustyLRAllocator>,
    ),
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    __variant2(__RustyLRData2),
    __variant3(__RustyLRData3),
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<
    __RustyLRAllocator,
    LangToken,
    u64,
    Option<LangToken>,
    Option<u64>,
>;
pub type Data = __Data<::rusty_lr::__prelude::Global>;
impl<__RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy> ::core::fmt::Debug
for __Data<__RustyLRAllocator> {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        match self {
            Self::__Allocator(never, _) => match *never {}
            Self::__terminals(..) => f.write_str(stringify!(__terminals)),
            Self::__variant1(..) => f.write_str(stringify!(__variant1)),
            Self::__variant2(..) => f.write_str(stringify!(__variant2)),
            Self::__variant3(..) => f.write_str(stringify!(__variant3)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct ProgramExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for ProgramExtracter {
    type StartType = u64;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: __Data<__RustyLRAllocator>) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            __Data::<__RustyLRAllocator>::__variant1(val) => Some(val),
            _ => None,
        }
    }
}
#[rustfmt::skip]
#[allow(
    unused_braces,
    unused_parens,
    unused_variables,
    non_snake_case,
    unused_mut,
    dead_code,
    unreachable_patterns
)]
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> __Data<__RustyLRAllocator> {
    #[inline(always)]
    fn __take__terminals<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> LangToken {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__terminals(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant1<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> u64 {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant1(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant2<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Option<LangToken> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant2(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant3<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Option<u64> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant3(value) = slot else { unreachable!() };
        value
    }
    ///Program -> Item+
    #[inline]
    fn reduce_Program_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut items = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ items })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Item -> create or_kw replace table ident lparen $sep(Column, comma, +) rparen semi
    #[inline]
    fn reduce_Item_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 9);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut cols = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Ident(id) = name else { unreachable!() };
                let col_sum = { cols.wrapping_add(0u64) };
                (id as u64).wrapping_mul(17).wrapping_add(col_sum).wrapping_add(101)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Item -> drop_kw if_kw exists view ident semi
    #[inline]
    fn reduce_Item_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Ident(id) = name else { unreachable!() };
                (id as u64).wrapping_mul(19).wrapping_add(202)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Item -> Attr+ pub_kw async_kw unsafe_kw fn_kw ident lparen $sep(Param, comma, *) rparen (arrow, ty)? Block
    #[inline]
    fn reduce_Item_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 9usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 10usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 11);
        }
        let mut body = Self::__take__variant1::<false>(__data_stack);
        let mut ret = Self::__take__variant2::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut params = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 4);
        let mut attrs = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Ident(id) = name else { unreachable!() };
                let attr_sum = { attrs.wrapping_add(0u64) };
                let param_sum = { params.wrapping_add(0u64) };
                let ret_val = match ret {
                    Some(LangToken::TypeName(t)) => t as u64,
                    _ => 0,
                };
                (id as u64)
                    .wrapping_add(attr_sum)
                    .wrapping_add(param_sum)
                    .wrapping_add(ret_val)
                    .wrapping_add(body)
                    .wrapping_add(303)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Item -> pub_kw? async_kw? unsafe_kw? fn_kw ident lparen $sep(Param, comma, *) rparen (arrow, ty)? Block
    #[inline]
    fn reduce_Item_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 9usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 10);
        }
        let mut body = Self::__take__variant1::<false>(__data_stack);
        let mut ret = Self::__take__variant2::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut params = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut u = Self::__take__variant2::<false>(__data_stack);
        let mut a = Self::__take__variant2::<false>(__data_stack);
        let mut p = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Ident(id) = name else { unreachable!() };
                let flags = (p.is_some() as u64) + ((a.is_some() as u64) << 1)
                    + ((u.is_some() as u64) << 2);
                let param_sum = { params.wrapping_add(0u64) };
                let ret_val = match ret {
                    Some(LangToken::TypeName(t)) => t as u64,
                    _ => 0,
                };
                (id as u64)
                    .wrapping_add(flags)
                    .wrapping_add(param_sum)
                    .wrapping_add(ret_val)
                    .wrapping_add(body)
                    .wrapping_add(404)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Attr -> hash lbracket ident rbracket
    #[inline]
    fn reduce_Attr_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Ident(id) = name else { unreachable!() };
                (id as u64).wrapping_add(7)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Column -> ident colon ty
    #[inline]
    fn reduce_Column_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut t = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Ident(id) = name else { unreachable!() };
                let LangToken::TypeName(tid) = t else { unreachable!() };
                (id as u64).wrapping_mul(3).wrapping_add(tid as u64)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Param -> ident colon ty
    #[inline]
    fn reduce_Param_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut t = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Ident(id) = name else { unreachable!() };
                let LangToken::TypeName(tid) = t else { unreachable!() };
                (id as u64).wrapping_mul(5).wrapping_add(tid as u64)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Block -> lbrace Stmt* rbrace
    #[inline]
    fn reduce_Block_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut stmts = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ stmts })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> let_kw mut_kw? ident (colon, ty)? eq Expr semi
    #[inline]
    fn reduce_Stmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut val = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ann = Self::__take__variant2::<false>(__data_stack);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        let mut m = Self::__take__variant2::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Ident(id) = name else { unreachable!() };
                let ann_val = match ann {
                    Some(LangToken::TypeName(t)) => t as u64,
                    _ => 0,
                };
                (id as u64)
                    .wrapping_add(m.is_some() as u64)
                    .wrapping_add(ann_val)
                    .wrapping_add(val)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> return_kw Expr? semi
    #[inline]
    fn reduce_Stmt_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut val = Self::__take__variant3::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ val.unwrap_or(0).wrapping_add(53) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> if_kw Expr Block (else_kw, Block)?
    #[inline]
    fn reduce_Stmt_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut else_blk = Self::__take__variant3::<false>(__data_stack);
        let mut then_blk = Self::__take__variant1::<false>(__data_stack);
        let mut cond = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                cond.wrapping_add(then_blk)
                    .wrapping_add(else_blk.unwrap_or(0))
                    .wrapping_add(71)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> Expr semi
    #[inline]
    fn reduce_Stmt_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut e = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ e.wrapping_add(11) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> Block
    #[inline]
    fn reduce_Stmt_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut b = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ b.wrapping_add(23) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr plus Expr
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr minus Expr
    #[inline]
    fn reduce_Expr_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_sub(b) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr star Expr
    #[inline]
    fn reduce_Expr_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_mul(b) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr slash Expr
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ if b == 0 { a } else { a / b } })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> ident lparen $sep(Expr, comma, *) rparen
    #[inline]
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut args = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Ident(id) = name else { unreachable!() };
                let arg_sum = { args.wrapping_add(0u64) };
                (id as u64).wrapping_mul(29).wrapping_add(arg_sum)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> ident
    #[inline]
    fn reduce_Expr_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Ident(id) = name else { unreachable!() };
                id as u64
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> int_lit
    #[inline]
    fn reduce_Expr_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut n = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let LangToken::Int(v) = n else { unreachable!() };
                v
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> lparen Expr rparen
    #[inline]
    fn reduce_Expr_7(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut e = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = e;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Item+ -> Item
    #[inline]
    fn reduce__ItemPlusInner8_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __step: fn(u64, u64) -> u64 = |acc, v| {
                acc.wrapping_mul(31).wrapping_add(v)
            };
            __step(0u64, A)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Item+ -> Item+ Item
    #[inline]
    fn reduce__ItemPlusInner8_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant1::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| {
                        acc.wrapping_mul(31).wrapping_add(v)
                    };
                    __step(*__rustylr_items, A)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Column, comma, +) -> $sep(Column, comma, +) comma Column
    #[inline]
    fn reduce__ColumnSepPlusInner10_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Attr+ -> Attr+ Attr
    #[inline]
    fn reduce__AttrPlusInner12_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant1::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(*__rustylr_items, A)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Param, comma, +) -> $sep(Param, comma, +) comma Param
    #[inline]
    fn reduce__ParamSepPlusInner14_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Param, comma, *) ->
    #[inline]
    fn reduce__ParamSepStar15_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = 0u64;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///(arrow, ty) -> arrow ty
    #[inline]
    fn reduce__Group16_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__terminals(__res);
        Ok(())
    }
    ///(arrow, ty)? -> (arrow, ty)
    #[inline]
    fn reduce___Group16Question17_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///(arrow, ty)? ->
    #[inline]
    fn reduce___Group16Question17_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///pub_kw? ->
    #[inline]
    fn reduce__pub_kwQuestion18_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///async_kw? ->
    #[inline]
    fn reduce__async_kwQuestion19_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///unsafe_kw? ->
    #[inline]
    fn reduce__unsafe_kwQuestion20_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///Stmt+ -> Stmt
    #[inline]
    fn reduce__StmtPlusInner21_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __step: fn(u64, u64) -> u64 = |acc, v| {
                acc.wrapping_mul(13).wrapping_add(v)
            };
            __step(1u64, A)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt+ -> Stmt+ Stmt
    #[inline]
    fn reduce__StmtPlusInner21_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant1::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| {
                        acc.wrapping_mul(13).wrapping_add(v)
                    };
                    __step(*__rustylr_items, A)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Stmt* ->
    #[inline]
    fn reduce__StmtStar22_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = 1u64;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///mut_kw? ->
    #[inline]
    fn reduce__mut_kwQuestion23_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///(colon, ty) -> colon ty
    #[inline]
    fn reduce__Group24_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__terminals(__res);
        Ok(())
    }
    ///(colon, ty)? -> (colon, ty)
    #[inline]
    fn reduce___Group24Question25_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///(colon, ty)? ->
    #[inline]
    fn reduce___Group24Question25_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///Expr? -> Expr
    #[inline]
    fn reduce__ExprQuestion26_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Expr? ->
    #[inline]
    fn reduce__ExprQuestion26_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///(else_kw, Block) -> else_kw Block
    #[inline]
    fn reduce__Group27_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///(else_kw, Block)? -> (else_kw, Block)
    #[inline]
    fn reduce___Group27Question28_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///(else_kw, Block)? ->
    #[inline]
    fn reduce___Group27Question28_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///$sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
    #[inline]
    fn reduce__ExprSepPlusInner29_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Expr, comma, *) ->
    #[inline]
    fn reduce__ExprSepStar30_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<LangToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = 0u64;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
}
#[rustfmt::skip]
#[allow(
    unused_braces,
    unused_parens,
    non_snake_case,
    non_camel_case_types,
    unused_variables
)]
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::SemanticValue for __Data<__RustyLRAllocator> {
    type Allocator = __RustyLRAllocator;
    #[inline]
    fn copy_branch(
        &self,
        _: fn(&Self) -> Self,
    ) -> ::rusty_lr::parser::allocation::AllocResult<Self> {
        #[allow(unused_imports)]
        use ::rusty_lr::parser::allocation::Ordinary as _;
        Ok(
            match self {
                Self::__terminals(__value) => {
                    Self::__terminals(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant1(__value) => {
                    Self::__variant1(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant2(__value) => {
                    Self::__variant2(
                        match __value {
                            Some(__item) => {
                                Some(
                                    (&::rusty_lr::parser::allocation::Leaf(__item))
                                        .copy_value()?,
                                )
                            }
                            None => None,
                        },
                    )
                }
                Self::__variant3(__value) => {
                    Self::__variant3(
                        match __value {
                            Some(__item) => {
                                Some(
                                    (&::rusty_lr::parser::allocation::Leaf(__item))
                                        .copy_value()?,
                                )
                            }
                            None => None,
                        },
                    )
                }
                Self::Empty => Self::Empty,
                Self::__Allocator(never, _) => match *never {}
            },
        )
    }
    type Term = LangToken;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = ();
    ::rusty_lr::__rusty_lr_spare_stack!(
        Data, < Parser as ::rusty_lr::parser::Parser > ::StateIndex
    );
    const COMPILED_BATCH: bool = true;
    #[inline(always)]
    #[allow(unreachable_code, unused_assignments)]
    fn compiled_batch<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (Self::Term, Self::Location, usize)>,
    >(
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<'_, Self, I, T>,
        values: &mut Vec<Self, __RustyLRAllocator>,
        loc: &mut Vec<Self::Location, __RustyLRAllocator>,
        offset: &mut u16,
    ) -> Result<(), ::rusty_lr::parser::Failure<(usize, Self::ReduceActionError)>> {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut state = states.last().unwrap().into_usize();
        let mut current = look.take();
        'tokens: while let Some((term, l, class)) = current {
            loop {
                state = match state {
                    1usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            4usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(12usize))?;
                                state = 12usize;
                                break;
                            }
                            34usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(14usize))?;
                                state = 14usize;
                                break;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(89usize))?;
                                Self::fold_init(values, 38u16 as usize)?;
                                state = 89usize;
                                break;
                            }
                            9usize | 10usize | 11usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32857usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    39usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    2usize => {
                        match (*offset as usize, class) {
                            (0, 1usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(2usize))?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 2usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(2usize))?;
                                    *offset = 2u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 3usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(2usize))?;
                                    *offset = 3u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 16usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values
                                        .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                    states.push_value(I::from_usize_unchecked(2usize))?;
                                    *offset = 4u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 19usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(3usize))?;
                                    *offset = 0u16;
                                }
                                state = 3usize;
                                break;
                            }
                            (1usize, 2usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 2u16;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            (2usize, 3usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 3u16;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            (3usize, 16usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                *offset = 4u16;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            (4usize, 19usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(3usize))?;
                                state = 3usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    3usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    4usize => {
                        match (*offset as usize, class) {
                            (0, 27usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(4usize))?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 18usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values
                                        .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                    states.push_value(I::from_usize_unchecked(5usize))?;
                                    *offset = 0u16;
                                }
                                state = 5usize;
                                break;
                            }
                            (1usize, 18usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(5usize))?;
                                state = 5usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    5usize => {
                        match class {
                            20usize | 25usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 3usize {
                                    32774usize
                                } else {
                                    32777usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    6usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    6usize => {
                        match class {
                            20usize | 25usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32775usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    25usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    7usize => {
                        match class {
                            25usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(8usize))?;
                                state = 8usize;
                                break;
                            }
                            20usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32778usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    27usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    8usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    9usize => {
                        match class {
                            20usize | 25usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32775usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    26usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    10usize => {
                        match (*offset as usize, class) {
                            (0, 20usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(10usize))?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 26usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(11usize))?;
                                    *offset = 0u16;
                                }
                                state = 11usize;
                                break;
                            }
                            (1usize, 26usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(11usize))?;
                                state = 11usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    11usize => {
                        match class {
                            0usize | 4usize | 8usize | 9usize | 10usize | 11usize
                            | 34usize => {
                                let depth = states.len() - 9usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 1usize {
                                    32786usize
                                } else {
                                    32789usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    1usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    12usize => {
                        match (*offset as usize, class) {
                            (0, 5usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(12usize))?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 6usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(12usize))?;
                                    *offset = 2u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 7usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(12usize))?;
                                    *offset = 3u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 16usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values
                                        .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                    states.push_value(I::from_usize_unchecked(12usize))?;
                                    *offset = 4u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 26usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(13usize))?;
                                    *offset = 0u16;
                                }
                                state = 13usize;
                                break;
                            }
                            (1usize, 6usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 2u16;
                                states.push_value(I::from_usize_unchecked(12usize))?;
                                state = 12usize;
                                break;
                            }
                            (2usize, 7usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 3u16;
                                states.push_value(I::from_usize_unchecked(12usize))?;
                                state = 12usize;
                                break;
                            }
                            (3usize, 16usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                *offset = 4u16;
                                states.push_value(I::from_usize_unchecked(12usize))?;
                                state = 12usize;
                                break;
                            }
                            (4usize, 26usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(13usize))?;
                                state = 13usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    13usize => {
                        match class {
                            0usize | 4usize | 8usize | 9usize | 10usize | 11usize
                            | 34usize => {
                                let depth = states.len() - 6usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 1usize {
                                    32786usize
                                } else {
                                    32789usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    2usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    14usize => {
                        match (*offset as usize, class) {
                            (0, 23usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(14usize))?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 16usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values
                                        .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                    states.push_value(I::from_usize_unchecked(14usize))?;
                                    *offset = 2u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 24usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(15usize))?;
                                    *offset = 0u16;
                                }
                                state = 15usize;
                                break;
                            }
                            (1usize, 16usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                *offset = 2u16;
                                states.push_value(I::from_usize_unchecked(14usize))?;
                                state = 14usize;
                                break;
                            }
                            (2usize, 24usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(15usize))?;
                                state = 15usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    15usize => {
                        match class {
                            8usize | 34usize => {
                                let depth = states.len() - 4usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 22usize {
                                    32791usize
                                } else {
                                    32787usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    5usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    18usize => {
                        match class {
                            0usize | 4usize | 8usize | 9usize | 10usize | 11usize
                            | 34usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32788usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    22usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    19usize => {
                        match class {
                            8usize | 34usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32790usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    28usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    20usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            4usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(12usize))?;
                                state = 12usize;
                                break;
                            }
                            34usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(14usize))?;
                                state = 14usize;
                                break;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(89usize))?;
                                Self::fold_init(values, 38u16 as usize)?;
                                state = 89usize;
                                break;
                            }
                            9usize | 10usize | 11usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32857usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    39usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    21usize => {
                        match class {
                            0usize | 4usize | 8usize | 9usize | 10usize | 11usize
                            | 34usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32788usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    23usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    22usize => {
                        match class {
                            34usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(14usize))?;
                                state = 14usize;
                                break;
                            }
                            8usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32792usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    30usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    23usize => {
                        match class {
                            8usize | 34usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32790usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    29usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    24usize => {
                        match (*offset as usize, class) {
                            (0, 8usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(24usize))?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 9usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(24usize))?;
                                    *offset = 2u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 10usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(24usize))?;
                                    *offset = 3u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 11usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(24usize))?;
                                    *offset = 4u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 16usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values
                                        .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                    states.push_value(I::from_usize_unchecked(24usize))?;
                                    *offset = 5u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 19usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(25usize))?;
                                    *offset = 0u16;
                                }
                                state = 25usize;
                                break;
                            }
                            (1usize, 9usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 2u16;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                break;
                            }
                            (2usize, 10usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 3u16;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                break;
                            }
                            (3usize, 11usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 4u16;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                break;
                            }
                            (4usize, 16usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                *offset = 5u16;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                break;
                            }
                            (5usize, 19usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(25usize))?;
                                state = 25usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    25usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                break;
                            }
                            20usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32800usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    34usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(33usize))?;
                                state = 33usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    26usize => {
                        match (*offset as usize, class) {
                            (0, 27usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(26usize))?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 18usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values
                                        .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                    states.push_value(I::from_usize_unchecked(27usize))?;
                                    *offset = 0u16;
                                }
                                state = 27usize;
                                break;
                            }
                            (1usize, 18usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    27usize => {
                        match class {
                            20usize | 25usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 30usize {
                                    32799usize
                                } else {
                                    32796usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    7usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    28usize => {
                        match class {
                            20usize | 25usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32797usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    31usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    29usize => {
                        match class {
                            25usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(30usize))?;
                                state = 30usize;
                                break;
                            }
                            20usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 25usize {
                                    32800usize
                                } else {
                                    32861usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    33usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    30usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    31usize => {
                        match class {
                            20usize | 25usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32797usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    32usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    32usize => {
                        match class {
                            20usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(33usize))?;
                                state = 33usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    33usize => {
                        match class {
                            28usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(34usize))?;
                                state = 34usize;
                                break;
                            }
                            21usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32805usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    37usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(38usize))?;
                                state = 38usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    34usize => {
                        match class {
                            18usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(35usize))?;
                                state = 35usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    35usize => {
                        match class {
                            21usize => {
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    32804usize & 0x8000 != 0,
                                    35usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    let origin = states[states.len() - 2usize - 1].into_usize();
                                    *look = Some((term, l, class));
                                    return Err(e.at(origin));
                                }
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 33usize {
                                    32805usize
                                } else {
                                    32863usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    36usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    36usize => {
                        match class {
                            21usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 33usize {
                                    32805usize
                                } else {
                                    32863usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    36usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    37usize => {
                        match class {
                            21usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(38usize))?;
                                state = 38usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    38usize => {
                        match class {
                            21usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                {
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(38usize))?;
                                }
                                loop {
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 21usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        values.push_value(Self::new_empty())?;
                                        states.push_value(I::from_usize_unchecked(38usize))?;
                                    }
                                }
                            }
                            5usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(39usize))?;
                                state = 39usize;
                                break;
                            }
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(61usize))?;
                                state = 61usize;
                                break;
                            }
                            14usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(71usize))?;
                                state = 71usize;
                                break;
                            }
                            22usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32849usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    47usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(82usize))?;
                                state = 82usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    39usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    40usize => {
                        match class {
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(41usize))?;
                                state = 41usize;
                                break;
                            }
                            20usize | 21usize | 25usize | 26usize | 30usize | 31usize
                            | 32usize | 33usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 7usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    19usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    41usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            20usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32824usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    61usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(57usize))?;
                                state = 57usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    42usize => {
                        match class {
                            20usize | 21usize | 25usize | 26usize | 30usize | 31usize
                            | 32usize | 33usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 7usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    20usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    43usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                {
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(43usize))?;
                                }
                                loop {
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 19usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        values.push_value(Self::new_empty())?;
                                        states.push_value(I::from_usize_unchecked(43usize))?;
                                    }
                                }
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    44usize => {
                        match class {
                            30usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(45usize))?;
                                state = 45usize;
                                break;
                            }
                            32usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(47usize))?;
                                state = 47usize;
                                break;
                            }
                            33usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                state = 49usize;
                                break;
                            }
                            31usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(51usize))?;
                                state = 51usize;
                                break;
                            }
                            20usize | 25usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32821usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    58usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    45usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    46usize => {
                        match class {
                            32usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(47usize))?;
                                state = 47usize;
                                break;
                            }
                            33usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                state = 49usize;
                                break;
                            }
                            20usize | 21usize | 25usize | 26usize | 30usize
                            | 31usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 7usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    14usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    47usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    48usize => {
                        match class {
                            20usize | 21usize | 25usize | 26usize | 30usize | 31usize
                            | 32usize | 33usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 7usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    16usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    49usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    50usize => {
                        match class {
                            20usize | 21usize | 25usize | 26usize | 30usize | 31usize
                            | 32usize | 33usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 7usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    17usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    51usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    52usize => {
                        match class {
                            32usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(47usize))?;
                                state = 47usize;
                                break;
                            }
                            33usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                state = 49usize;
                                break;
                            }
                            20usize | 21usize | 25usize | 26usize | 30usize
                            | 31usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 7usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    15usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    53usize => {
                        match class {
                            25usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(54usize))?;
                                state = 54usize;
                                break;
                            }
                            20usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32824usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    60usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(57usize))?;
                                state = 57usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    54usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    55usize => {
                        match class {
                            30usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(45usize))?;
                                state = 45usize;
                                break;
                            }
                            32usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(47usize))?;
                                state = 47usize;
                                break;
                            }
                            33usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                state = 49usize;
                                break;
                            }
                            31usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(51usize))?;
                                state = 51usize;
                                break;
                            }
                            20usize | 25usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32821usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    59usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    56usize => {
                        match class {
                            20usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(57usize))?;
                                state = 57usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    57usize => {
                        match class {
                            20usize | 21usize | 25usize | 26usize | 30usize | 31usize
                            | 32usize | 33usize => {
                                let depth = states.len() - 4usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 7usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    18usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    58usize => {
                        match class {
                            30usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(45usize))?;
                                state = 45usize;
                                break;
                            }
                            32usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(47usize))?;
                                state = 47usize;
                                break;
                            }
                            33usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                state = 49usize;
                                break;
                            }
                            31usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(51usize))?;
                                state = 51usize;
                                break;
                            }
                            20usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(59usize))?;
                                state = 59usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    59usize => {
                        match class {
                            20usize | 21usize | 25usize | 26usize | 30usize | 31usize
                            | 32usize | 33usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 7usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    21usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    60usize => {
                        match class {
                            21usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(38usize))?;
                                state = 38usize;
                                break;
                            }
                            30usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(45usize))?;
                                state = 45usize;
                                break;
                            }
                            32usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(47usize))?;
                                state = 47usize;
                                break;
                            }
                            33usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                state = 49usize;
                                break;
                            }
                            31usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(51usize))?;
                                state = 51usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    61usize => {
                        match class {
                            13usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(62usize))?;
                                Self::fold_init(values, 48u16 as usize)?;
                                state = 62usize;
                                break;
                            }
                            16usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32830usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    49usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    62usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(63usize))?;
                                state = 63usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    63usize => {
                        match class {
                            27usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(64usize))?;
                                state = 64usize;
                                break;
                            }
                            29usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32835usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    52usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(68usize))?;
                                state = 68usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    64usize => {
                        match class {
                            18usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(65usize))?;
                                state = 65usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    65usize => {
                        match class {
                            29usize => {
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    32834usize & 0x8000 != 0,
                                    50usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    let origin = states[states.len() - 2usize - 1].into_usize();
                                    *look = Some((term, l, class));
                                    return Err(e.at(origin));
                                }
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32835usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    51usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states[depth + 1] = I::from_usize_unchecked(68usize);
                                states.truncate(depth + 2);
                                values.push_value(Self::new_empty())?;
                                state = 68usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    66usize => {
                        match class {
                            29usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32835usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    51usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(68usize))?;
                                state = 68usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    67usize => {
                        match class {
                            29usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(68usize))?;
                                state = 68usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    68usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    69usize => {
                        match class {
                            30usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(45usize))?;
                                state = 45usize;
                                break;
                            }
                            32usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(47usize))?;
                                state = 47usize;
                                break;
                            }
                            33usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                state = 49usize;
                                break;
                            }
                            31usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(51usize))?;
                                state = 51usize;
                                break;
                            }
                            26usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(70usize))?;
                                state = 70usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    70usize => {
                        match class {
                            5usize | 12usize | 14usize | 16usize | 17usize | 19usize
                            | 21usize | 22usize => {
                                let depth = states.len() - 7usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 38usize {
                                    32844usize
                                } else {
                                    32848usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    9usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    71usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            26usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32841usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    54usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(74usize))?;
                                state = 74usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    72usize => {
                        match class {
                            30usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(45usize))?;
                                state = 45usize;
                                break;
                            }
                            32usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(47usize))?;
                                state = 47usize;
                                break;
                            }
                            33usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                state = 49usize;
                                break;
                            }
                            31usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(51usize))?;
                                state = 51usize;
                                break;
                            }
                            26usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32841usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    53usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(74usize))?;
                                state = 74usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    73usize => {
                        match class {
                            26usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(74usize))?;
                                state = 74usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    74usize => {
                        match class {
                            5usize | 12usize | 14usize | 16usize | 17usize | 19usize
                            | 21usize | 22usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 38usize {
                                    32844usize
                                } else {
                                    32848usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    10usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    75usize => {
                        match class {
                            5usize | 12usize | 14usize | 16usize | 17usize | 19usize
                            | 21usize | 22usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 38usize {
                                    32844usize
                                } else {
                                    32848usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    13usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    76usize => {
                        match class {
                            5usize | 12usize | 14usize | 16usize | 17usize | 19usize
                            | 21usize | 22usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32847usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    44usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    77usize => {
                        match class {
                            30usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(45usize))?;
                                state = 45usize;
                                break;
                            }
                            32usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(47usize))?;
                                state = 47usize;
                                break;
                            }
                            33usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                state = 49usize;
                                break;
                            }
                            31usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(51usize))?;
                                state = 51usize;
                                break;
                            }
                            26usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(78usize))?;
                                state = 78usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    78usize => {
                        match class {
                            5usize | 12usize | 14usize | 16usize | 17usize | 19usize
                            | 21usize | 22usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 38usize {
                                    32844usize
                                } else {
                                    32848usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    12usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    79usize => {
                        match class {
                            21usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(38usize))?;
                                state = 38usize;
                                break;
                            }
                            5usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(39usize))?;
                                state = 39usize;
                                break;
                            }
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                state = 40usize;
                                break;
                            }
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                state = 42usize;
                                break;
                            }
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(43usize))?;
                                state = 43usize;
                                break;
                            }
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(61usize))?;
                                state = 61usize;
                                break;
                            }
                            14usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(71usize))?;
                                state = 71usize;
                                break;
                            }
                            22usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32849usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    46usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(82usize))?;
                                state = 82usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    80usize => {
                        match class {
                            5usize | 12usize | 14usize | 16usize | 17usize | 19usize
                            | 21usize | 22usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32847usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    45usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    81usize => {
                        match class {
                            22usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(82usize))?;
                                state = 82usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    82usize => {
                        match class {
                            0usize | 4usize | 5usize | 8usize | 9usize | 10usize
                            | 11usize | 12usize | 14usize | 15usize | 16usize | 17usize
                            | 19usize | 21usize | 22usize | 34usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 5usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    8usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    83usize => {
                        match class {
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(84usize))?;
                                state = 84usize;
                                break;
                            }
                            5usize | 12usize | 14usize | 16usize | 17usize | 19usize
                            | 21usize | 22usize => {
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    32855usize & 0x8000 != 0,
                                    57usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    let origin = states[states.len() - 0usize - 1].into_usize();
                                    *look = Some((term, l, class));
                                    return Err(e.at(origin));
                                }
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 38usize {
                                    32844usize
                                } else {
                                    32848usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    11usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    84usize => {
                        match class {
                            21usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(38usize))?;
                                state = 38usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    85usize => {
                        match class {
                            5usize | 12usize | 14usize | 16usize | 17usize | 19usize
                            | 21usize | 22usize => {
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    32854usize & 0x8000 != 0,
                                    55usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    let origin = states[states.len() - 2usize - 1].into_usize();
                                    *look = Some((term, l, class));
                                    return Err(e.at(origin));
                                }
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32855usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    56usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    86usize => {
                        match class {
                            5usize | 12usize | 14usize | 16usize | 17usize | 19usize
                            | 21usize | 22usize => {
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    32855usize & 0x8000 != 0,
                                    56usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    let origin = states[states.len() - 1usize - 1].into_usize();
                                    *look = Some((term, l, class));
                                    return Err(e.at(origin));
                                }
                                let depth = states.len() - 4usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 38usize {
                                    32844usize
                                } else {
                                    32848usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    11usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    87usize => {
                        match class {
                            5usize | 12usize | 14usize | 16usize | 17usize | 19usize
                            | 21usize | 22usize => {
                                let depth = states.len() - 4usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 38usize {
                                    32844usize
                                } else {
                                    32848usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    11usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    88usize => {
                        match class {
                            0usize | 4usize | 8usize | 9usize | 10usize | 11usize
                            | 34usize => {
                                let depth = states.len() - 11usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 1usize {
                                    32786usize
                                } else {
                                    32789usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    3usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    89usize => {
                        match class {
                            9usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(90usize))?;
                                Self::fold_init(values, 40u16 as usize)?;
                                state = 90usize;
                                break;
                            }
                            10usize | 11usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32858usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    41usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    90usize => {
                        match class {
                            10usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(91usize))?;
                                Self::fold_init(values, 42u16 as usize)?;
                                state = 91usize;
                                break;
                            }
                            11usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32859usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    43usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    91usize => {
                        match (*offset as usize, class) {
                            (0, 11usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(91usize))?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 16usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values
                                        .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                    states.push_value(I::from_usize_unchecked(91usize))?;
                                    *offset = 2u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 19usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(92usize))?;
                                    *offset = 0u16;
                                }
                                state = 92usize;
                                break;
                            }
                            (1usize, 16usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                *offset = 2u16;
                                states.push_value(I::from_usize_unchecked(91usize))?;
                                state = 91usize;
                                break;
                            }
                            (2usize, 19usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(92usize))?;
                                state = 92usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    92usize => {
                        match class {
                            16usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                break;
                            }
                            20usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32861usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    34usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(94usize))?;
                                state = 94usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    93usize => {
                        match class {
                            20usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(94usize))?;
                                state = 94usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    94usize => {
                        match class {
                            28usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(34usize))?;
                                state = 34usize;
                                break;
                            }
                            21usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32863usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    37usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(38usize))?;
                                state = 38usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    95usize => {
                        match class {
                            21usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(38usize))?;
                                state = 38usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    96usize => {
                        match class {
                            0usize | 4usize | 8usize | 9usize | 10usize | 11usize
                            | 34usize => {
                                let depth = states.len() - 10usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 1usize {
                                    32786usize
                                } else {
                                    32789usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    4usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    _ => {
                        *look = Some((term, l, class));
                        return Ok(());
                    }
                };
            }
            *consumed += 1;
            current = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
        }
        Ok(())
    }
    type Location = ::rusty_lr::DefaultLocation;
    const ELIDE_NOOP_LOCATION_STACK: bool = <::rusty_lr::DefaultLocation as ::rusty_lr::Location>::IS_NOOP;
    const HAS_SHARED_REDUCTIONS: bool = false;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(
        term: Self::Term,
        allocator: Self::Allocator,
    ) -> ::rusty_lr::parser::allocation::AllocResult<Self> {
        Ok(Self::__terminals(term))
    }
    #[inline(always)]
    fn reduce_action(
        data_stack: &mut Vec<Self, __RustyLRAllocator>,
        location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        push_data: bool,
        rule_index: usize,
        lookahead: &::rusty_lr::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), ::rusty_lr::parser::Failure<Self::ReduceActionError>> {
        match rule_index {
            0usize => {
                Self::reduce_Program_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            1usize => {
                Self::reduce_Item_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_Item_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::reduce_Item_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_Item_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_Attr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_Column_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_Param_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            8usize => {
                Self::reduce_Block_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            9usize => {
                Self::reduce_Stmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            10usize => {
                Self::reduce_Stmt_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce_Stmt_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize => {
                Self::reduce_Stmt_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce_Stmt_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce_Expr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            15usize => {
                Self::reduce_Expr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            16usize => {
                Self::reduce_Expr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            17usize => {
                Self::reduce_Expr_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            18usize => {
                Self::reduce_Expr_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            19usize => {
                Self::reduce_Expr_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            20usize => {
                Self::reduce_Expr_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            21usize => {
                Self::reduce_Expr_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            22usize => {
                Self::reduce__ItemPlusInner8_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            23usize => {
                Self::reduce__ItemPlusInner8_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            26usize => {
                Self::reduce__ColumnSepPlusInner10_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            29usize => {
                Self::reduce__AttrPlusInner12_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            32usize => {
                Self::reduce__ParamSepPlusInner14_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            34usize => {
                Self::reduce__ParamSepStar15_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            35usize => {
                Self::reduce__Group16_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            36usize => {
                Self::reduce___Group16Question17_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            37usize => {
                Self::reduce___Group16Question17_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            39usize => {
                Self::reduce__pub_kwQuestion18_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            41usize => {
                Self::reduce__async_kwQuestion19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            43usize => {
                Self::reduce__unsafe_kwQuestion20_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            44usize => {
                Self::reduce__StmtPlusInner21_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            45usize => {
                Self::reduce__StmtPlusInner21_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            47usize => {
                Self::reduce__StmtStar22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            49usize => {
                Self::reduce__mut_kwQuestion23_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            50usize => {
                Self::reduce__Group24_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            51usize => {
                Self::reduce___Group24Question25_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce___Group24Question25_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            53usize => {
                Self::reduce__ExprQuestion26_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            54usize => {
                Self::reduce__ExprQuestion26_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            55usize => {
                Self::reduce__Group27_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce___Group27Question28_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            57usize => {
                Self::reduce___Group27Question28_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            59usize => {
                Self::reduce__ExprSepPlusInner29_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            61usize => {
                Self::reduce__ExprSepStar30_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            24usize | 25usize | 27usize | 28usize | 30usize | 31usize | 33usize | 46usize
            | 58usize | 60usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            _ => {
                unreachable!("Invalid Rule: {}", rule_index);
            }
        }
    }
    const HAS_LIST_FOLDS: bool = true;
    #[inline(always)]
    fn planned_list_fold(rule_index: usize) -> ::rusty_lr::parser::table::FoldAction {
        match rule_index {
            22usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777238u32),
            23usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554455u32),
            25usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777241u32),
            26usize => ::rusty_lr::parser::table::FoldAction::from_packed(33619994u32),
            28usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777244u32),
            29usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554461u32),
            31usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777247u32),
            32usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620000u32),
            44usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777260u32),
            45usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554477u32),
            58usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777274u32),
            59usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620027u32),
            _ => ::rusty_lr::parser::table::FoldAction::None,
        }
    }
    #[inline]
    fn fold_init(
        data_stack: &mut Vec<Self, __RustyLRAllocator>,
        rule_index: usize,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        let __rustylr_allocator = *data_stack.allocator();
        match rule_index {
            22usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| {
                        acc.wrapping_mul(31).wrapping_add(v)
                    };
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            25usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            28usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            31usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            38usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                *slot = Self::__variant2(__res);
            }
            40usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                *slot = Self::__variant2(__res);
            }
            42usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                *slot = Self::__variant2(__res);
            }
            44usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| {
                        acc.wrapping_mul(13).wrapping_add(v)
                    };
                    __step(1u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            48usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                *slot = Self::__variant2(__res);
            }
            58usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            _ => unreachable!("Invalid fold_init rule: {}", rule_index),
        }
        Ok(())
    }
    #[inline]
    fn fold_append(
        data_stack: &mut Vec<Self, __RustyLRAllocator>,
        rule_index: usize,
        pop_extra: usize,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        let __rustylr_allocator = *data_stack.allocator();
        match rule_index {
            23usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |acc, v| {
                                acc.wrapping_mul(31).wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            26usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |acc, v| {
                                acc.wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            29usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |acc, v| {
                                acc.wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            32usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |acc, v| {
                                acc.wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            45usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |acc, v| {
                                acc.wrapping_mul(13).wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            59usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |acc, v| {
                                acc.wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
        Ok(())
    }
}
::rusty_lr::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (LangToken, "LangToken", false, &
    ["%tokentype", "(arrow, ty)", "(colon, ty)"]), (u64, "u64", false, &
    ["$sep(Column, comma, +)", "$sep(Expr, comma, *)", "$sep(Expr, comma, +)",
    "$sep(Param, comma, *)", "$sep(Param, comma, +)", "(else_kw, Block)", "Attr",
    "Attr+", "Block", "Column", "Expr", "Item", "Item+", "Param", "Program", "Stmt",
    "Stmt*", "Stmt+"]), (Option < LangToken >, "Option<LangToken>", false, &
    ["(arrow, ty)?", "(colon, ty)?", "async_kw?", "mut_kw?", "pub_kw?", "unsafe_kw?"]),
    (Option < u64 >, "Option<u64>", false, & ["(else_kw, Block)?", "Expr?"])
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr::parser::table::PackedActions<u8, 39usize, 32usize>,
>;
/// A lightweight parser struct that references the static parser tables and production rules.
///
/// Since this struct only holds `'static` references to shared, read-only static parser tables,
/// it is extremely cheap to instantiate, copy, or clone, and takes very little space.
#[allow(unused_braces, unused_parens, unused_variables, non_snake_case, unused_mut)]
#[derive(Clone, Copy)]
pub struct Parser;
unsafe impl ::core::marker::Send for Parser {}
unsafe impl ::core::marker::Sync for Parser {}
#[rustfmt::skip]
impl Parser {
    const __ROWS: ::rusty_lr::parser::table::SerializedRows = ::rusty_lr::parser::table::SerializedRows {
        rule_names: &[
            0, 1, 1, 1, 1, 2, 3, 4, 5, 6, 6, 6, 6, 6, 7, 7, 7, 7, 7, 7, 7, 7, 8, 8, 9,
            10, 10, 11, 12, 12, 13, 14, 14, 15, 15, 16, 17, 17, 18, 18, 19, 19, 20, 20,
            21, 21, 22, 22, 23, 23, 24, 25, 25, 26, 26, 27, 28, 28, 29, 29, 30, 30, 31,
        ],
        rule_lengths: &[
            1, 9, 6, 11, 10, 4, 3, 3, 3, 7, 3, 4, 2, 1, 3, 3, 3, 3, 4, 1, 1, 3, 1, 2, 1,
            1, 3, 1, 1, 2, 1, 1, 3, 1, 0, 2, 1, 0, 1, 0, 1, 0, 1, 0, 1, 2, 1, 0, 1, 0, 2,
            1, 0, 1, 0, 2, 1, 0, 1, 3, 1, 0, 3,
        ],
        shift_term_data: &[
            2147516454, 65536, 393220, 2150400008, 458786, 2147614736, 262169,
            2147614736, 2148040741, 65536, 393220, 2150400008, 458786, 458786,
            2148335632, 983065, 2148335632, 1081364, 1114140, 2148630546, 1245205,
            1277957, 1998860, 2326542, 2148794384, 2148859921, 1409043, 1245205,
            2148794384, 2148859921, 1409043, 1343507, 2148794384, 2148859921, 1409043,
            2148794384, 2148859921, 1409043, 1474590, 1671199, 1540128, 1605665,
            2148794384, 2148859921, 1409043, 1540128, 1605665, 2148794384, 2148859921,
            1409043, 2148794384, 2148859921, 1409043, 2148794384, 2148859921, 1409043,
            1540128, 1605665, 1769497, 2148794384, 2148859921, 1409043, 1474590, 1671199,
            1540128, 1605665, 1867796, 1933332, 1474590, 1671199, 1540128, 1605665,
            1245205, 1474590, 1671199, 1540128, 1605665, 2149515277, 2149548048, 2097179,
            2149613586, 2228253, 2148794384, 2148859921, 1409043, 2293786, 1474590,
            1671199, 1540128, 1605665, 2148794384, 2148859921, 1409043, 1474590, 1671199,
            1540128, 1605665, 2424858, 2555930, 1474590, 1671199, 1540128, 1605665,
            1277957, 1998860, 2326542, 2148794384, 2148859921, 1409043, 1245205, 2686998,
            2752527, 1245205, 2150432777, 2150465546, 2148335632, 3080212, 1114140,
            1245205,
        ],
        shift_term_offsets: &[
            0, 1, 5, 5, 6, 6, 6, 6, 7, 8, 8, 8, 8, 8, 8, 8, 8, 9, 9, 9, 9, 13, 13, 14,
            14, 14, 15, 15, 15, 15, 16, 17, 17, 18, 19, 20, 20, 20, 21, 28, 31, 32, 35,
            35, 38, 42, 45, 47, 50, 50, 53, 53, 56, 58, 59, 62, 66, 67, 67, 72, 72, 77,
            78, 79, 80, 81, 81, 81, 82, 85, 90, 90, 93, 97, 98, 98, 98, 98, 103, 103,
            110, 110, 111, 111, 112, 113, 113, 113, 113, 113, 114, 115, 115, 116, 117,
            118, 119, 119, 119,
        ],
        shift_term_folds: &[
            3, 16777254, 11, 16777254, 77, 16777264, 113, 16777256, 114, 16777258,
        ],
        shift_nonterm_data: &[
            2148007936, 2148073473, 2148106242, 2148139016, 2150662153, 2148204556,
            2148270093, 2150400018, 2147680259, 2147713034, 2147811339, 2147778563,
            2148171777, 2148106242, 2148204556, 2148270093, 2150400018, 2148237314,
            2148401156, 2148433934, 2148532239, 2148499460, 2148663312, 2148696081,
            2150367237, 2149941253, 2149974022, 2150006791, 2150072341, 2150137878,
            2149449735, 2148925447, 2149220381, 2149318686, 2149384199, 2148990983,
            2149056519, 2149122055, 2149187591, 2149285895, 2150203397, 2149515287,
            2149646360, 2149679129, 2149744647, 2149842951, 2149875738, 2149941253,
            2150105094, 2150006791, 2150301723, 2150334492, 2150268933, 2150432787,
            2150465556, 2148401156, 2148433934, 2150531087, 2148663312, 2150596625,
            2150629381,
        ],
        shift_nonterm_offsets: &[
            0, 0, 8, 8, 11, 11, 11, 11, 11, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
            12, 17, 17, 18, 18, 18, 21, 21, 21, 21, 21, 22, 22, 22, 24, 24, 24, 24, 25,
            30, 31, 31, 34, 34, 35, 35, 36, 36, 37, 37, 38, 38, 39, 39, 39, 40, 40, 40,
            40, 40, 40, 41, 42, 42, 44, 44, 44, 44, 44, 45, 45, 45, 47, 47, 47, 47, 47,
            47, 47, 47, 50, 50, 50, 50, 52, 53, 53, 53, 53, 53, 54, 55, 55, 58, 58, 60,
            61, 61, 61,
        ],
        reduce_data: &[
            9, 1, 39, 10, 1, 39, 11, 1, 39, 20, 1, 6, 25, 1, 6, 20, 1, 25, 25, 1, 25, 20,
            1, 27, 20, 1, 26, 25, 1, 26, 0, 1, 1, 4, 1, 1, 8, 1, 1, 9, 1, 1, 10, 1, 1,
            11, 1, 1, 34, 1, 1, 37, 1, 1, 0, 1, 2, 4, 1, 2, 8, 1, 2, 9, 1, 2, 10, 1, 2,
            11, 1, 2, 34, 1, 2, 37, 1, 2, 8, 1, 5, 34, 1, 5, 0, 1, 22, 4, 1, 22, 8, 1,
            22, 9, 1, 22, 10, 1, 22, 11, 1, 22, 34, 1, 22, 37, 1, 22, 8, 1, 28, 34, 1,
            28, 9, 1, 39, 10, 1, 39, 11, 1, 39, 37, 1, 24, 0, 1, 23, 4, 1, 23, 8, 1, 23,
            9, 1, 23, 10, 1, 23, 11, 1, 23, 34, 1, 23, 37, 1, 23, 8, 1, 30, 8, 1, 29, 34,
            1, 29, 20, 1, 34, 20, 1, 7, 25, 1, 7, 20, 1, 31, 25, 1, 31, 20, 1, 33, 20, 1,
            32, 25, 1, 32, 21, 1, 37, 21, 1, 35, 21, 1, 36, 22, 1, 47, 20, 1, 19, 21, 1,
            19, 25, 1, 19, 26, 1, 19, 30, 1, 19, 31, 1, 19, 32, 1, 19, 33, 1, 19, 20, 1,
            61, 20, 1, 20, 21, 1, 20, 25, 1, 20, 26, 1, 20, 30, 1, 20, 31, 1, 20, 32, 1,
            20, 33, 1, 20, 20, 1, 58, 25, 1, 58, 20, 1, 14, 21, 1, 14, 25, 1, 14, 26, 1,
            14, 30, 1, 14, 31, 1, 14, 20, 1, 16, 21, 1, 16, 25, 1, 16, 26, 1, 16, 30, 1,
            16, 31, 1, 16, 32, 1, 16, 33, 1, 16, 20, 1, 17, 21, 1, 17, 25, 1, 17, 26, 1,
            17, 30, 1, 17, 31, 1, 17, 32, 1, 17, 33, 1, 17, 20, 1, 15, 21, 1, 15, 25, 1,
            15, 26, 1, 15, 30, 1, 15, 31, 1, 15, 20, 1, 60, 20, 1, 59, 25, 1, 59, 20, 1,
            18, 21, 1, 18, 25, 1, 18, 26, 1, 18, 30, 1, 18, 31, 1, 18, 32, 1, 18, 33, 1,
            18, 20, 1, 21, 21, 1, 21, 25, 1, 21, 26, 1, 21, 30, 1, 21, 31, 1, 21, 32, 1,
            21, 33, 1, 21, 16, 1, 49, 29, 1, 52, 29, 1, 50, 29, 1, 51, 5, 1, 9, 12, 1, 9,
            14, 1, 9, 16, 1, 9, 17, 1, 9, 19, 1, 9, 21, 1, 9, 22, 1, 9, 26, 1, 54, 26, 1,
            53, 5, 1, 10, 12, 1, 10, 14, 1, 10, 16, 1, 10, 17, 1, 10, 19, 1, 10, 21, 1,
            10, 22, 1, 10, 5, 1, 13, 12, 1, 13, 14, 1, 13, 16, 1, 13, 17, 1, 13, 19, 1,
            13, 21, 1, 13, 22, 1, 13, 5, 1, 44, 12, 1, 44, 14, 1, 44, 16, 1, 44, 17, 1,
            44, 19, 1, 44, 21, 1, 44, 22, 1, 44, 5, 1, 12, 12, 1, 12, 14, 1, 12, 16, 1,
            12, 17, 1, 12, 19, 1, 12, 21, 1, 12, 22, 1, 12, 22, 1, 46, 5, 1, 45, 12, 1,
            45, 14, 1, 45, 16, 1, 45, 17, 1, 45, 19, 1, 45, 21, 1, 45, 22, 1, 45, 0, 1,
            8, 4, 1, 8, 5, 1, 8, 8, 1, 8, 9, 1, 8, 10, 1, 8, 11, 1, 8, 12, 1, 8, 14, 1,
            8, 15, 1, 8, 16, 1, 8, 17, 1, 8, 19, 1, 8, 21, 1, 8, 22, 1, 8, 34, 1, 8, 37,
            1, 8, 5, 1, 57, 12, 1, 57, 14, 1, 57, 16, 1, 57, 17, 1, 57, 19, 1, 57, 21, 1,
            57, 22, 1, 57, 5, 1, 55, 12, 1, 55, 14, 1, 55, 16, 1, 55, 17, 1, 55, 19, 1,
            55, 21, 1, 55, 22, 1, 55, 5, 1, 56, 12, 1, 56, 14, 1, 56, 16, 1, 56, 17, 1,
            56, 19, 1, 56, 21, 1, 56, 22, 1, 56, 5, 1, 11, 12, 1, 11, 14, 1, 11, 16, 1,
            11, 17, 1, 11, 19, 1, 11, 21, 1, 11, 22, 1, 11, 0, 1, 3, 4, 1, 3, 8, 1, 3, 9,
            1, 3, 10, 1, 3, 11, 1, 3, 34, 1, 3, 37, 1, 3, 10, 1, 41, 11, 1, 41, 11, 1,
            43, 20, 1, 34, 21, 1, 37, 0, 1, 4, 4, 1, 4, 8, 1, 4, 9, 1, 4, 10, 1, 4, 11,
            1, 4, 34, 1, 4, 37, 1, 4, 37, 1, 0,
        ],
        reduce_offsets: &[
            0, 0, 9, 9, 9, 9, 15, 21, 24, 24, 30, 30, 54, 54, 78, 78, 84, 84, 84, 108,
            114, 126, 150, 153, 159, 159, 162, 162, 168, 174, 177, 177, 183, 183, 186,
            186, 189, 192, 192, 195, 195, 219, 222, 246, 246, 252, 252, 270, 270, 294,
            294, 318, 318, 336, 339, 339, 345, 345, 369, 369, 393, 393, 396, 396, 399,
            399, 402, 405, 405, 405, 405, 429, 432, 435, 435, 459, 483, 507, 507, 531,
            534, 558, 558, 609, 633, 633, 657, 681, 705, 729, 735, 738, 738, 741, 741,
            744, 744, 768, 771,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = LangToken;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u8;
    type ReduceRules = u8;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CONFLICTS: bool = false;
    const HAS_CHAINS: bool = true;
    const HAS_TERMINAL_FOLDS: bool = true;
    #[inline(always)]
    fn default_reduction(state: usize, class: Self::TermClass) -> Option<usize> {
        static MASKS: [u64; 98usize] = [
            0u64, 0u64, 0u64, 0u64, 0u64, 34603008u64, 34603008u64, 0u64, 0u64,
            34603008u64, 0u64, 154618826513u64, 0u64, 154618826513u64, 0u64,
            17179869440u64, 0u64, 0u64, 154618826513u64, 17179869440u64, 0u64,
            154618826513u64, 0u64, 17179869440u64, 0u64, 0u64, 0u64, 34603008u64,
            34603008u64, 0u64, 0u64, 34603008u64, 0u64, 0u64, 0u64, 2097152u64,
            2097152u64, 0u64, 0u64, 0u64, 0u64, 0u64, 16209936384u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 16209936384u64, 0u64, 16209936384u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 16209936384u64, 0u64, 16209936384u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 536870912u64, 536870912u64, 0u64, 0u64, 0u64, 7032864u64, 0u64, 0u64,
            0u64, 7032864u64, 7032864u64, 7032864u64, 0u64, 7032864u64, 0u64, 7032864u64,
            0u64, 154625892145u64, 0u64, 0u64, 7032864u64, 7032864u64, 7032864u64,
            154618826513u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 154618826513u64,
            137438953472u64,
        ];
        static RULES: [u16; 98usize] = [
            0u16, 0u16, 0u16, 0u16, 0u16, 7u16, 26u16, 0u16, 0u16, 27u16, 0u16, 2u16,
            0u16, 3u16, 0u16, 6u16, 0u16, 0u16, 23u16, 29u16, 0u16, 24u16, 0u16, 30u16,
            0u16, 0u16, 0u16, 8u16, 32u16, 0u16, 0u16, 33u16, 0u16, 0u16, 0u16, 36u16,
            37u16, 0u16, 0u16, 0u16, 0u16, 0u16, 21u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            17u16, 0u16, 18u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 19u16, 0u16, 22u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 51u16, 52u16, 0u16, 0u16, 0u16, 10u16, 0u16,
            0u16, 0u16, 11u16, 14u16, 45u16, 0u16, 13u16, 0u16, 46u16, 0u16, 9u16, 0u16,
            0u16, 56u16, 57u16, 12u16, 4u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            5u16, 1u16,
        ];
        let rule = RULES[state];
        if rule == 0 {
            return None;
        }
        let t = class as usize;
        if MASKS[state * 1usize + t / 64] & (1 << (t % 64)) != 0 {
            Some((rule - 1) as usize)
        } else {
            None
        }
    }
    const DIRECT: Option<::rusty_lr::parser::table::DirectTables> = {
        static ACTIONS: [u32; 3822usize] = Parser::__ROWS.actions::<3822usize>(39usize);
        static GOTOS: [u16; 3136usize] = Parser::__ROWS.gotos::<3136usize>(32usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 39usize,
            goto_width: 32usize,
            actions: &ACTIONS,
            gotos: &GOTOS,
            folds: Self::__ROWS.shift_term_folds,
        })
    };
    fn get_tables() -> &'static Tables {
        use ::rusty_lr::parser::table::{ChainStep, RuleInfo, ShiftTarget, StaticState};
        #[allow(long_running_const_eval)]
        static TABLES: Tables = {
            let names = Parser::__ROWS.rule_names;
            let lengths = Parser::__ROWS.rule_lengths;
            let mut rules = [RuleInfo {
                lhs: NonTerminals::from_usize(0),
                len: 0,
            }; 63usize];
            let mut i = 0;
            while i < 63usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 98usize];
            states[17usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[
                2, 3, 5, 4, 5, 2, 10, 11, 2, 12, 13, 5, 14, 15, 3, 24, 25, 6, 26, 27, 2,
                91, 92, 3,
            ];
            const STEPS: &[u16] = &[
                1, 2, 3, 32784, 19, 27, 32786, 20, 26, 5, 6, 7, 32784, 26, 23, 32784, 24,
                8, 9, 10, 11, 32784, 19, 27, 32786, 11, 32784, 19,
            ];
            let mut steps = [ChainStep {
                expected: TerminalClasses::from_usize(0),
                target: ShiftTarget::new(0, false),
                next_offset: 0,
            }; 28usize];
            let mut cursor = 0usize;
            i = 0;
            while i < CHAINS.len() {
                let state = CHAINS[i] as usize;
                let exit = CHAINS[i + 1] as usize;
                let len = CHAINS[i + 2] as usize;
                states[state] = StaticState::Chain(cursor as u32);
                let mut offset = 0;
                while offset < len {
                    let raw = STEPS[cursor];
                    offset += 1;
                    steps[cursor] = ChainStep {
                        expected: TerminalClasses::from_usize((raw & 0x7fff) as usize),
                        target: ShiftTarget::new(
                            (if offset == len { exit } else { state }) as u8,
                            raw >> 15 != 0,
                        ),
                        next_offset: if offset == len { 0 } else { offset as u16 },
                    };
                    cursor += 1;
                }
                i += 3;
            }
            Tables {
                actions: ::rusty_lr::parser::table::PackedActions {
                    direct: <Parser as ::rusty_lr::parser::Parser>::DIRECT.unwrap(),
                    rule_ids: &{
                        let mut ids = [0; 63usize];
                        let mut i = 0;
                        while i < 63usize {
                            ids[i] = i as u8;
                            i += 1;
                        }
                        ids
                    },
                },
                states: &{ states },
                rules: &{ rules },
                steps: &{ steps },
                terminal: TerminalClasses::from_usize,
                nonterminal: NonTerminals::from_usize,
            }
        };
        &TABLES
    }
    #[doc(hidden)]
    fn __rusty_lr_parser_version() -> (usize, usize, usize) {
        (5, 2, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (2, 2, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (5, 2, 0)
    }
}

// ==============================Generated Codes End===============================
        