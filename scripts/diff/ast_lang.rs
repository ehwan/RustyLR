
// ================================User Codes Begin================================
use crate::tokens::{AstExpr, AstItem, AstStmt, AstToken};

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 25
# of states: 78

0: Module -> Item+
1: Item -> kw_fn ident lparen $sep(Param, comma, *) rparen (arrow, ident)? Block
2: Item -> kw_raw lbracket [^rbracket]+ rbracket semi
3: Param -> ident colon ident
4: Block -> lbrace Stmt* rbrace
5: Stmt -> kw_let ident (colon, ident)? eq Expr semi
6: Stmt -> kw_return Expr? semi
7: Stmt -> kw_if Expr Block (kw_else, Block)?
8: Stmt -> Expr semi
9: Expr -> Expr plus Expr
10: Expr -> Expr minus Expr
11: Expr -> Expr star Expr
12: Expr -> Expr slash Expr
13: Expr -> ident lparen $sep(Expr, comma, *) rparen
14: Expr -> ident
15: Expr -> str_lit
16: Expr -> int_lit
17: Expr -> lparen Expr rparen
18: Item+ -> Item
19: Item+ -> Item+ Item
20: Item+ -> Item+
21: $sep(Param, comma, +) -> Param
22: $sep(Param, comma, +) -> $sep(Param, comma, +) comma Param
23: $sep(Param, comma, *) -> $sep(Param, comma, +)
24: $sep(Param, comma, *) ->
25: (arrow, ident) -> arrow ident
26: (arrow, ident)? -> (arrow, ident)
27: (arrow, ident)? ->
28: [^rbracket] -> kw_fn
29: [^rbracket] -> kw_let
30: [^rbracket] -> kw_if
31: [^rbracket] -> kw_else
32: [^rbracket] -> kw_return
33: [^rbracket] -> kw_raw
34: [^rbracket] -> ident
35: [^rbracket] -> str_lit
36: [^rbracket] -> int_lit
37: [^rbracket] -> lparen
38: [^rbracket] -> rparen
39: [^rbracket] -> lbrace
40: [^rbracket] -> rbrace
41: [^rbracket] -> lbracket
42: [^rbracket] -> comma
43: [^rbracket] -> semi
44: [^rbracket] -> colon
45: [^rbracket] -> arrow
46: [^rbracket] -> eq
47: [^rbracket] -> plus
48: [^rbracket] -> minus
49: [^rbracket] -> star
50: [^rbracket] -> slash
51: [^rbracket] -> <Others>
52: [^rbracket]+ -> [^rbracket]
53: [^rbracket]+ -> [^rbracket]+ [^rbracket]
54: [^rbracket]+ -> [^rbracket]+
55: Stmt+ -> Stmt
56: Stmt+ -> Stmt+ Stmt
57: Stmt* -> Stmt+
58: Stmt* ->
59: (colon, ident) -> colon ident
60: (colon, ident)? -> (colon, ident)
61: (colon, ident)? ->
62: Expr? -> Expr
63: Expr? ->
64: (kw_else, Block) -> kw_else Block
65: (kw_else, Block)? -> (kw_else, Block)
66: (kw_else, Block)? ->
67: $sep(Expr, comma, +) -> Expr
68: $sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
69: $sep(Expr, comma, *) -> $sep(Expr, comma, +)
70: $sep(Expr, comma, *) ->
71: Augmented -> VirtualStart(0) Module eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
/**Parse `Module` from an iterator of `AstToken` tokens.

`ModuleContext::new(()).parse(input)` returns the first successful `(value, userdata)` pair or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `Vec<AstItem<$allocator>, $allocator>`
- **User data** `()`
- **Location** `::rusty_lr::DefaultLocation`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. If the user data implements `Default`, `default()` also works. `new_in((), allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
#[allow(non_camel_case_types, dead_code)]
pub type ModuleContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ModuleDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
///Depth-first context for [`ModuleContext`]. The allocator can be a borrowed handle.
pub type ModuleDfsContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    __Data<__RustyLRAllocator>,
    ModuleExtracter,
    u8,
    1usize,
    {
        <Data as ::rusty_lr::parser::semantic_value::SemanticValue>::HAS_LIST_FOLDS
            as usize
    },
    ::core::option::Option<
        ::rusty_lr::__prelude::Box<__Payloads<__RustyLRAllocator>, __RustyLRAllocator>,
    >,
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

At a failing position, `term()` identifies the `AstToken` token or EOF. `location()` borrows the location of type `::rusty_lr::DefaultLocation`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr::DefaultReduceActionError`. Each entry in `branch_errors` owns user data of type `()`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    AstToken,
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
    kw_fn,
    kw_let,
    kw_if,
    kw_else,
    kw_return,
    kw_raw,
    ident,
    str_lit,
    int_lit,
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
    __rustylr_other_terminals,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 28usize, "Terminal class index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::rusty_lr::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = AstToken;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::kw_fn => "kw_fn",
            TerminalClasses::kw_let => "kw_let",
            TerminalClasses::kw_if => "kw_if",
            TerminalClasses::kw_else => "kw_else",
            TerminalClasses::kw_return => "kw_return",
            TerminalClasses::kw_raw => "kw_raw",
            TerminalClasses::ident => "ident",
            TerminalClasses::str_lit => "str_lit",
            TerminalClasses::int_lit => "int_lit",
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
            AstToken::Fn => TerminalClasses::kw_fn,
            AstToken::Let => TerminalClasses::kw_let,
            AstToken::If => TerminalClasses::kw_if,
            AstToken::Else => TerminalClasses::kw_else,
            AstToken::Return => TerminalClasses::kw_return,
            AstToken::Raw => TerminalClasses::kw_raw,
            AstToken::Ident(_) => TerminalClasses::ident,
            AstToken::StrLit(_) => TerminalClasses::str_lit,
            AstToken::Int(_) => TerminalClasses::int_lit,
            AstToken::LParen => TerminalClasses::lparen,
            AstToken::RParen => TerminalClasses::rparen,
            AstToken::LBrace => TerminalClasses::lbrace,
            AstToken::RBrace => TerminalClasses::rbrace,
            AstToken::LBracket => TerminalClasses::lbracket,
            AstToken::RBracket => TerminalClasses::rbracket,
            AstToken::Comma => TerminalClasses::comma,
            AstToken::Semi => TerminalClasses::semi,
            AstToken::Colon => TerminalClasses::colon,
            AstToken::Arrow => TerminalClasses::arrow,
            AstToken::Eq => TerminalClasses::eq,
            AstToken::Plus => TerminalClasses::plus,
            AstToken::Minus => TerminalClasses::minus,
            AstToken::Star => TerminalClasses::star,
            AstToken::Slash => TerminalClasses::slash,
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
    Module,
    Item,
    Param,
    Block,
    Stmt,
    Expr,
    _ItemPlusInner6,
    _ItemPlus7,
    _ParamSepPlusInner8,
    _ParamSepStar9,
    _Group10,
    __Group10Question11,
    _TermSet12,
    __TermSet12PlusInner13,
    __TermSet12Plus14,
    _StmtPlusInner15,
    _StmtStar16,
    _Group17,
    __Group17Question18,
    _ExprQuestion19,
    _Group20,
    __Group20Question21,
    _ExprSepPlusInner22,
    _ExprSepStar23,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 25usize, "Non-terminal index out of bounds");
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
            NonTerminals::Module => "Module",
            NonTerminals::Item => "Item",
            NonTerminals::Param => "Param",
            NonTerminals::Block => "Block",
            NonTerminals::Stmt => "Stmt",
            NonTerminals::Expr => "Expr",
            NonTerminals::_ItemPlusInner6 => "Item+",
            NonTerminals::_ItemPlus7 => "Item+",
            NonTerminals::_ParamSepPlusInner8 => "$sep(Param, comma, +)",
            NonTerminals::_ParamSepStar9 => "$sep(Param, comma, *)",
            NonTerminals::_Group10 => "(arrow, ident)",
            NonTerminals::__Group10Question11 => "(arrow, ident)?",
            NonTerminals::_TermSet12 => "[^rbracket]",
            NonTerminals::__TermSet12PlusInner13 => "[^rbracket]+",
            NonTerminals::__TermSet12Plus14 => "[^rbracket]+",
            NonTerminals::_StmtPlusInner15 => "Stmt+",
            NonTerminals::_StmtStar16 => "Stmt*",
            NonTerminals::_Group17 => "(colon, ident)",
            NonTerminals::__Group17Question18 => "(colon, ident)?",
            NonTerminals::_ExprQuestion19 => "Expr?",
            NonTerminals::_Group20 => "(kw_else, Block)",
            NonTerminals::__Group20Question21 => "(kw_else, Block)?",
            NonTerminals::_ExprSepPlusInner22 => "$sep(Expr, comma, +)",
            NonTerminals::_ExprSepStar23 => "$sep(Expr, comma, *)",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Module => None,
            NonTerminals::Item => None,
            NonTerminals::Param => None,
            NonTerminals::Block => None,
            NonTerminals::Stmt => None,
            NonTerminals::Expr => None,
            NonTerminals::_ItemPlusInner6 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ItemPlus7 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_ParamSepPlusInner8 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ParamSepStar9 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group10 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group10Question11 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_TermSet12 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::__TermSet12PlusInner13 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__TermSet12Plus14 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_StmtPlusInner15 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_StmtStar16 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group17 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group17Question18 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ExprQuestion19 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group20 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group20Question21 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ExprSepPlusInner22 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ExprSepStar23 => {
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
    __RustyLRData4,
    __RustyLRData5,
    __RustyLRData6,
    __RustyLRData7,
    __RustyLRData8,
    __RustyLRData9,
    __RustyLRData10,
    __RustyLRData11,
    __RustyLRData12,
> {
    __Allocator(
        ::core::convert::Infallible,
        ::core::marker::PhantomData<__RustyLRAllocator>,
    ),
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    __variant2(__RustyLRData2),
    __variant3(__RustyLRData3),
    __variant4(__RustyLRData4),
    __variant5(__RustyLRData5),
    __variant6(__RustyLRData6),
    __variant7(__RustyLRData7),
    __variant8(__RustyLRData8),
    __variant9(__RustyLRData9),
    __variant10(__RustyLRData10),
    __variant11(__RustyLRData11),
    __variant12(__RustyLRData12),
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<
    __RustyLRAllocator,
    AstToken,
    Vec<AstItem<__RustyLRAllocator>, __RustyLRAllocator>,
    AstItem<__RustyLRAllocator>,
    (String, String),
    Vec<AstStmt<__RustyLRAllocator>, __RustyLRAllocator>,
    AstStmt<__RustyLRAllocator>,
    AstExpr<__RustyLRAllocator>,
    Vec<(String, String), __RustyLRAllocator>,
    Option<AstToken>,
    Vec<AstToken, __RustyLRAllocator>,
    Option<AstExpr<__RustyLRAllocator>>,
    Option<Vec<AstStmt<__RustyLRAllocator>, __RustyLRAllocator>>,
    Vec<AstExpr<__RustyLRAllocator>, __RustyLRAllocator>,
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
            Self::__variant4(..) => f.write_str(stringify!(__variant4)),
            Self::__variant5(..) => f.write_str(stringify!(__variant5)),
            Self::__variant6(..) => f.write_str(stringify!(__variant6)),
            Self::__variant7(..) => f.write_str(stringify!(__variant7)),
            Self::__variant8(..) => f.write_str(stringify!(__variant8)),
            Self::__variant9(..) => f.write_str(stringify!(__variant9)),
            Self::__variant10(..) => f.write_str(stringify!(__variant10)),
            Self::__variant11(..) => f.write_str(stringify!(__variant11)),
            Self::__variant12(..) => f.write_str(stringify!(__variant12)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct ModuleExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for ModuleExtracter {
    type StartType = Vec<AstItem<__RustyLRAllocator>, __RustyLRAllocator>;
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
    ) -> AstToken {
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
    ) -> Vec<AstItem<__RustyLRAllocator>, __RustyLRAllocator> {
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
    ) -> AstItem<__RustyLRAllocator> {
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
    ) -> (String, String) {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant3(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant4<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<AstStmt<__RustyLRAllocator>, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant4(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant5<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> AstStmt<__RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant5(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant6<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> AstExpr<__RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant6(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant7<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<(String, String), __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant7(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant8<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Option<AstToken> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant8(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant9<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<AstToken, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant9(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant10<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Option<AstExpr<__RustyLRAllocator>> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant10(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant11<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Option<Vec<AstStmt<__RustyLRAllocator>, __RustyLRAllocator>> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant11(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant12<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<AstExpr<__RustyLRAllocator>, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant12(value) = slot else { unreachable!() };
        value
    }
    ///Item -> kw_fn ident lparen $sep(Param, comma, *) rparen (arrow, ident)? Block
    #[inline]
    fn reduce_Item_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        let mut body = Self::__take__variant4::<false>(__data_stack);
        let mut ret = Self::__take__variant8::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut params = Self::__take__variant7::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(name) = name else { unreachable!() };
                let ret = ret
                    .map(|t| {
                        let AstToken::Ident(s) = t else { unreachable!() };
                        s
                    });
                AstItem::Func {
                    name,
                    params,
                    ret,
                    body,
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///Item -> kw_raw lbracket [^rbracket]+ rbracket semi
    #[inline]
    fn reduce_Item_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut toks = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstItem::Raw(toks) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///Param -> ident colon ident
    #[inline]
    fn reduce_Param_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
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
        let mut ty = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(n) = name else { unreachable!() };
                let AstToken::Ident(t) = ty else { unreachable!() };
                (n, t)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Block -> lbrace Stmt* rbrace
    #[inline]
    fn reduce_Block_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut stmts = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = stmts;
        __data_stack.push_value(Self::__variant4(__res))?;
        Ok(())
    }
    ///Stmt -> kw_let ident (colon, ident)? eq Expr semi
    #[inline]
    fn reduce_Stmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut value = Self::__take__variant6::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ty = Self::__take__variant8::<false>(__data_stack);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(name) = name else { unreachable!() };
                let ty = ty
                    .map(|t| {
                        let AstToken::Ident(s) = t else { unreachable!() };
                        s
                    });
                AstStmt::Let { name, ty, value }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant5(__res))?;
        Ok(())
    }
    ///Stmt -> kw_return Expr? semi
    #[inline]
    fn reduce_Stmt_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant10(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut value = Self::__take__variant10::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstStmt::Return(value) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant5(__res))?;
        Ok(())
    }
    ///Stmt -> kw_if Expr Block (kw_else, Block)?
    #[inline]
    fn reduce_Stmt_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant11(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut else_blk = Self::__take__variant11::<false>(__data_stack);
        let mut then_blk = Self::__take__variant4::<false>(__data_stack);
        let mut cond = Self::__take__variant6::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                AstStmt::If {
                    cond,
                    then_blk,
                    else_blk,
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant5(__res))?;
        Ok(())
    }
    ///Stmt -> Expr semi
    #[inline]
    fn reduce_Stmt_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut e = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstStmt::Expr(e) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///Expr -> Expr plus Expr
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant6::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstExpr::BinOp(b'+', Box::new(a), Box::new(b)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(__res);
        Ok(())
    }
    ///Expr -> Expr minus Expr
    #[inline]
    fn reduce_Expr_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant6::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstExpr::BinOp(b'-', Box::new(a), Box::new(b)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(__res);
        Ok(())
    }
    ///Expr -> Expr star Expr
    #[inline]
    fn reduce_Expr_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant6::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstExpr::BinOp(b'*', Box::new(a), Box::new(b)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(__res);
        Ok(())
    }
    ///Expr -> Expr slash Expr
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant6::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstExpr::BinOp(b'/', Box::new(a), Box::new(b)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(__res);
        Ok(())
    }
    ///Expr -> ident lparen $sep(Expr, comma, *) rparen
    #[inline]
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant12(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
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
        let mut args = Self::__take__variant12::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut callee = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(callee) = callee else { unreachable!() };
                AstExpr::Call { callee, args }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(__res);
        Ok(())
    }
    ///Expr -> ident
    #[inline]
    fn reduce_Expr_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
                let AstToken::Ident(name) = name else { unreachable!() };
                AstExpr::Ident(name)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(__res);
        Ok(())
    }
    ///Expr -> str_lit
    #[inline]
    fn reduce_Expr_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
        let mut s = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::StrLit(s) = s else { unreachable!() };
                AstExpr::StrLit(s)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(__res);
        Ok(())
    }
    ///Expr -> int_lit
    #[inline]
    fn reduce_Expr_7(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
                let AstToken::Int(n) = n else { unreachable!() };
                AstExpr::Int(n)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(__res);
        Ok(())
    }
    ///Expr -> lparen Expr rparen
    #[inline]
    fn reduce_Expr_8(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut e = Self::__take__variant6::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = e;
        __data_stack.push_value(Self::__variant6(__res))?;
        Ok(())
    }
    ///Item+ -> Item
    #[inline]
    fn reduce__ItemPlusInner6_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Item+ -> Item+ Item
    #[inline]
    fn reduce__ItemPlusInner6_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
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
        let mut A = Self::__take__variant2::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Param, comma, +) -> Param
    #[inline]
    fn reduce__ParamSepPlusInner8_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant7(__res);
        Ok(())
    }
    ///$sep(Param, comma, +) -> $sep(Param, comma, +) comma Param
    #[inline]
    fn reduce__ParamSepPlusInner8_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant7(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant7(__rustylr_items) => __rustylr_items.push_value(__token1)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Param, comma, *) ->
    #[inline]
    fn reduce__ParamSepStar9_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant7(__res))?;
        Ok(())
    }
    ///(arrow, ident) -> arrow ident
    #[inline]
    fn reduce__Group10_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = __token1;
        __data_stack.push_value(Self::__terminals(__res))?;
        Ok(())
    }
    ///(arrow, ident)? -> (arrow, ident)
    #[inline]
    fn reduce___Group10Question11_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
        *__data_stack.last_mut().unwrap() = Self::__variant8(__res);
        Ok(())
    }
    ///(arrow, ident)? ->
    #[inline]
    fn reduce___Group10Question11_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant8(__res))?;
        Ok(())
    }
    ///[^rbracket]+ -> [^rbracket]
    #[inline]
    fn reduce___TermSet12PlusInner13_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
        let __res = {
            let __first = A;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///[^rbracket]+ -> [^rbracket]+ [^rbracket]
    #[inline]
    fn reduce___TermSet12PlusInner13_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__terminals::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant9(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Stmt+ -> Stmt
    #[inline]
    fn reduce__StmtPlusInner15_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant5(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant4(__res);
        Ok(())
    }
    ///Stmt+ -> Stmt+ Stmt
    #[inline]
    fn reduce__StmtPlusInner15_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant5::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant4(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Stmt* ->
    #[inline]
    fn reduce__StmtStar16_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant4(__res))?;
        Ok(())
    }
    ///(colon, ident) -> colon ident
    #[inline]
    fn reduce__Group17_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = __token1;
        __data_stack.push_value(Self::__terminals(__res))?;
        Ok(())
    }
    ///(colon, ident)? -> (colon, ident)
    #[inline]
    fn reduce___Group17Question18_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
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
        *__data_stack.last_mut().unwrap() = Self::__variant8(__res);
        Ok(())
    }
    ///(colon, ident)? ->
    #[inline]
    fn reduce___Group17Question18_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant8(__res))?;
        Ok(())
    }
    ///Expr? -> Expr
    #[inline]
    fn reduce__ExprQuestion19_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant10(__res);
        Ok(())
    }
    ///Expr? ->
    #[inline]
    fn reduce__ExprQuestion19_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant10(__res))?;
        Ok(())
    }
    ///(kw_else, Block) -> kw_else Block
    #[inline]
    fn reduce__Group20_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = __token1;
        __data_stack.push_value(Self::__variant4(__res))?;
        Ok(())
    }
    ///(kw_else, Block)? -> (kw_else, Block)
    #[inline]
    fn reduce___Group20Question21_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant4::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
        Ok(())
    }
    ///(kw_else, Block)? ->
    #[inline]
    fn reduce___Group20Question21_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant11(__res))?;
        Ok(())
    }
    ///$sep(Expr, comma, +) -> Expr
    #[inline]
    fn reduce__ExprSepPlusInner22_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant12(__res);
        Ok(())
    }
    ///$sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
    #[inline]
    fn reduce__ExprSepPlusInner22_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant12(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant6::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant12(__rustylr_items) => __rustylr_items.push_value(__token1)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Expr, comma, *) ->
    #[inline]
    fn reduce__ExprSepStar23_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant12(__res))?;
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
                        ::rusty_lr::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant2(__value) => {
                    Self::__variant2(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant3(__value) => {
                    Self::__variant3((
                        (&::rusty_lr::parser::allocation::Leaf(&(__value).0))
                            .copy_value()?,
                        (&::rusty_lr::parser::allocation::Leaf(&(__value).1))
                            .copy_value()?,
                    ))
                }
                Self::__variant4(__value) => {
                    Self::__variant4(
                        ::rusty_lr::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant5(__value) => {
                    Self::__variant5(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant6(__value) => {
                    Self::__variant6(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant7(__value) => {
                    Self::__variant7(
                        ::rusty_lr::parser::allocation::copy_list(
                            __value,
                            |__item| Ok((
                                (&::rusty_lr::parser::allocation::Leaf(&(__item).0))
                                    .copy_value()?,
                                (&::rusty_lr::parser::allocation::Leaf(&(__item).1))
                                    .copy_value()?,
                            )),
                        )?,
                    )
                }
                Self::__variant8(__value) => {
                    Self::__variant8(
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
                Self::__variant9(__value) => {
                    Self::__variant9(
                        ::rusty_lr::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant10(__value) => {
                    Self::__variant10(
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
                Self::__variant11(__value) => {
                    Self::__variant11(
                        match __value {
                            Some(__item) => {
                                Some(
                                    ::rusty_lr::parser::allocation::copy_list(
                                        __item,
                                        |__item| Ok(
                                            (&::rusty_lr::parser::allocation::Leaf(__item))
                                                .copy_value()?,
                                        ),
                                    )?,
                                )
                            }
                            None => None,
                        },
                    )
                }
                Self::__variant12(__value) => {
                    Self::__variant12(
                        ::rusty_lr::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::Empty => Self::Empty,
                Self::__Allocator(never, _) => match *never {}
            },
        )
    }
    type Term = AstToken;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = ();
    const TYPED_STACK: bool = true;
    #[inline(always)]
    fn payloads(
        allocator: Self::Allocator,
    ) -> impl ::rusty_lr::parser::semantic_value::PayloadStack<Self> {
        <__Payloads<
            __RustyLRAllocator,
        > as ::rusty_lr::parser::semantic_value::PayloadStack<Self>>::new_in(allocator)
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
    #[inline]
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
                Self::reduce_Param_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_Block_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_Stmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_Stmt_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_Stmt_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            8usize => {
                Self::reduce_Stmt_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            9usize => {
                Self::reduce_Expr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            10usize => {
                Self::reduce_Expr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce_Expr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize => {
                Self::reduce_Expr_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce_Expr_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce_Expr_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            15usize => {
                Self::reduce_Expr_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            16usize => {
                Self::reduce_Expr_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            17usize => {
                Self::reduce_Expr_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            18usize => {
                Self::reduce__ItemPlusInner6_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            19usize => {
                Self::reduce__ItemPlusInner6_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            21usize => {
                Self::reduce__ParamSepPlusInner8_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            22usize => {
                Self::reduce__ParamSepPlusInner8_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            24usize => {
                Self::reduce__ParamSepStar9_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            25usize => {
                Self::reduce__Group10_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            26usize => {
                Self::reduce___Group10Question11_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            27usize => {
                Self::reduce___Group10Question11_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce___TermSet12PlusInner13_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            53usize => {
                Self::reduce___TermSet12PlusInner13_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            55usize => {
                Self::reduce__StmtPlusInner15_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce__StmtPlusInner15_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            58usize => {
                Self::reduce__StmtStar16_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            59usize => {
                Self::reduce__Group17_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            60usize => {
                Self::reduce___Group17Question18_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            61usize => {
                Self::reduce___Group17Question18_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            62usize => {
                Self::reduce__ExprQuestion19_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            63usize => {
                Self::reduce__ExprQuestion19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            64usize => {
                Self::reduce__Group20_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            65usize => {
                Self::reduce___Group20Question21_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            66usize => {
                Self::reduce___Group20Question21_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            67usize => {
                Self::reduce__ExprSepPlusInner22_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            68usize => {
                Self::reduce__ExprSepPlusInner22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            70usize => {
                Self::reduce__ExprSepStar23_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            20usize | 23usize | 54usize | 57usize | 69usize => {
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
            18usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777234u32),
            19usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554451u32),
            21usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777237u32),
            22usize => ::rusty_lr::parser::table::FoldAction::from_packed(33619990u32),
            52usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777268u32),
            53usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554485u32),
            55usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777271u32),
            56usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554488u32),
            67usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777283u32),
            68usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620036u32),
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
            18usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant2(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant1(__res);
            }
            21usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant3(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant7(__res);
            }
            52usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant9(__res);
            }
            55usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant5(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant4(__res);
            }
            67usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant6(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant12(__res);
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
            19usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant2(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            22usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant3(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant7(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            53usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant9(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            56usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant4(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            68usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant6(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant12(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
        Ok(())
    }
}
::rusty_lr::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (AstToken, "AstToken", false, & ["%tokentype",
    "(arrow, ident)", "(colon, ident)", "[^rbracket]"]), (Vec < AstItem
    <__RustyLRAllocator >, __RustyLRAllocator >, "Vec<AstItem<$allocator>, $allocator>",
    false, & ["Item+", "Module"]), (AstItem <__RustyLRAllocator >, "AstItem<$allocator>",
    false, & ["Item"]), ((String, String), "(String, String)", false, & ["Param"]), (Vec
    < AstStmt <__RustyLRAllocator >, __RustyLRAllocator >,
    "Vec<AstStmt<$allocator>, $allocator>", false, & ["(kw_else, Block)", "Block",
    "Stmt*", "Stmt+"]), (AstStmt <__RustyLRAllocator >, "AstStmt<$allocator>", false, &
    ["Stmt"]), (AstExpr <__RustyLRAllocator >, "AstExpr<$allocator>", false, & ["Expr"]),
    (Vec < (String, String), __RustyLRAllocator >, "Vec<(String, String), $allocator>",
    false, & ["$sep(Param, comma, *)", "$sep(Param, comma, +)"]), (Option < AstToken >,
    "Option<AstToken>", false, & ["(arrow, ident)?", "(colon, ident)?"]), (Vec <
    AstToken, __RustyLRAllocator >, "Vec<AstToken, $allocator>", false, &
    ["[^rbracket]+"]), (Option < AstExpr <__RustyLRAllocator > >,
    "Option<AstExpr<$allocator>>", false, & ["Expr?"]), (Option < Vec < AstStmt
    <__RustyLRAllocator >, __RustyLRAllocator > >,
    "Option<Vec<AstStmt<$allocator>, $allocator>>", false, & ["(kw_else, Block)?"]), (Vec
    < AstExpr <__RustyLRAllocator >, __RustyLRAllocator >,
    "Vec<AstExpr<$allocator>, $allocator>", false, & ["$sep(Expr, comma, *)",
    "$sep(Expr, comma, +)"])
}
#[allow(non_snake_case)]
#[doc(hidden)]
#[derive(Clone)]
pub struct __Columns<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator,
    __RustyLRData0,
    __RustyLRData1,
    __RustyLRData2,
    __RustyLRData3,
    __RustyLRData4,
    __RustyLRData5,
    __RustyLRData6,
    __RustyLRData7,
    __RustyLRData8,
    __RustyLRData9,
    __RustyLRData10,
    __RustyLRData11,
    __RustyLRData12,
> {
    allocator: __RustyLRAllocator,
    __terminals: __RustyLRData0,
    __variant1: __RustyLRData1,
    __variant2: __RustyLRData2,
    __variant3: __RustyLRData3,
    __variant4: __RustyLRData4,
    __variant5: __RustyLRData5,
    __variant6: __RustyLRData6,
    __variant7: __RustyLRData7,
    __variant8: __RustyLRData8,
    __variant9: __RustyLRData9,
    __variant10: __RustyLRData10,
    __variant11: __RustyLRData11,
    __variant12: __RustyLRData12,
}
#[doc(hidden)]
pub type __Payloads<__RustyLRAllocator> = __Columns<
    __RustyLRAllocator,
    <::rusty_lr::parser::semantic_value::Slot<
        { ::core::mem::size_of::<AstToken>() <= 64 },
    > as ::rusty_lr::parser::semantic_value::RecursiveStorage<
        AstToken,
        __RustyLRAllocator,
        4usize,
    >>::Stack,
    <::rusty_lr::parser::semantic_value::Slot<
        {
            ::core::mem::size_of::<
                Vec<
                    AstItem<::rusty_lr::__prelude::Global>,
                    ::rusty_lr::__prelude::Global,
                >,
            >() <= 128
        },
    > as ::rusty_lr::parser::semantic_value::PayloadStorage<
        Vec<AstItem<__RustyLRAllocator>, __RustyLRAllocator>,
        __RustyLRAllocator,
    >>::Stack,
    <::rusty_lr::parser::semantic_value::Slot<
        { ::core::mem::size_of::<AstItem<::rusty_lr::__prelude::Global>>() <= 128 },
    > as ::rusty_lr::parser::semantic_value::PayloadStorage<
        AstItem<__RustyLRAllocator>,
        __RustyLRAllocator,
    >>::Stack,
    <::rusty_lr::parser::semantic_value::Slot<
        { ::core::mem::size_of::<(String, String)>() <= 128 },
    > as ::rusty_lr::parser::semantic_value::PayloadStorage<
        (String, String),
        __RustyLRAllocator,
    >>::Stack,
    <::rusty_lr::parser::semantic_value::Slot<
        {
            ::core::mem::size_of::<
                Vec<
                    AstStmt<::rusty_lr::__prelude::Global>,
                    ::rusty_lr::__prelude::Global,
                >,
            >() <= 64
        },
    > as ::rusty_lr::parser::semantic_value::RecursiveStorage<
        Vec<AstStmt<__RustyLRAllocator>, __RustyLRAllocator>,
        __RustyLRAllocator,
        2usize,
    >>::Stack,
    <::rusty_lr::parser::semantic_value::Slot<
        { ::core::mem::size_of::<AstStmt<::rusty_lr::__prelude::Global>>() <= 128 },
    > as ::rusty_lr::parser::semantic_value::PayloadStorage<
        AstStmt<__RustyLRAllocator>,
        __RustyLRAllocator,
    >>::Stack,
    Vec<AstExpr<__RustyLRAllocator>, __RustyLRAllocator>,
    <::rusty_lr::parser::semantic_value::Slot<
        {
            ::core::mem::size_of::<
                Vec<(String, String), ::rusty_lr::__prelude::Global>,
            >() <= 128
        },
    > as ::rusty_lr::parser::semantic_value::PayloadStorage<
        Vec<(String, String), __RustyLRAllocator>,
        __RustyLRAllocator,
    >>::Stack,
    <::rusty_lr::parser::semantic_value::Slot<
        { ::core::mem::size_of::<Option<AstToken>>() <= 64 },
    > as ::rusty_lr::parser::semantic_value::RecursiveStorage<
        Option<AstToken>,
        __RustyLRAllocator,
        2usize,
    >>::Stack,
    <::rusty_lr::parser::semantic_value::Slot<
        { ::core::mem::size_of::<Vec<AstToken, ::rusty_lr::__prelude::Global>>() <= 128 },
    > as ::rusty_lr::parser::semantic_value::PayloadStorage<
        Vec<AstToken, __RustyLRAllocator>,
        __RustyLRAllocator,
    >>::Stack,
    <::rusty_lr::parser::semantic_value::Slot<
        {
            ::core::mem::size_of::<Option<AstExpr<::rusty_lr::__prelude::Global>>>()
                <= 128
        },
    > as ::rusty_lr::parser::semantic_value::PayloadStorage<
        Option<AstExpr<__RustyLRAllocator>>,
        __RustyLRAllocator,
    >>::Stack,
    <::rusty_lr::parser::semantic_value::Slot<
        {
            ::core::mem::size_of::<
                Option<
                    Vec<
                        AstStmt<::rusty_lr::__prelude::Global>,
                        ::rusty_lr::__prelude::Global,
                    >,
                >,
            >() <= 128
        },
    > as ::rusty_lr::parser::semantic_value::PayloadStorage<
        Option<Vec<AstStmt<__RustyLRAllocator>, __RustyLRAllocator>>,
        __RustyLRAllocator,
    >>::Stack,
    <::rusty_lr::parser::semantic_value::Slot<
        {
            ::core::mem::size_of::<
                Vec<
                    AstExpr<::rusty_lr::__prelude::Global>,
                    ::rusty_lr::__prelude::Global,
                >,
            >() <= 64
        },
    > as ::rusty_lr::parser::semantic_value::RecursiveStorage<
        Vec<AstExpr<__RustyLRAllocator>, __RustyLRAllocator>,
        __RustyLRAllocator,
        2usize,
    >>::Stack,
>;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> __Payloads<__RustyLRAllocator> {
    #[inline(always)]
    fn push_value(
        &mut self,
        value: __Data<__RustyLRAllocator>,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        let tag = match value {
            __Data::<__RustyLRAllocator>::__terminals(x) => {
                self.__terminals.push_value(x)?;
                1
            }
            __Data::<__RustyLRAllocator>::__variant1(x) => {
                self.__variant1.push_value(x)?;
                2
            }
            __Data::<__RustyLRAllocator>::__variant2(x) => {
                self.__variant2.push_value(x)?;
                3
            }
            __Data::<__RustyLRAllocator>::__variant3(x) => {
                self.__variant3.push_value(x)?;
                4
            }
            __Data::<__RustyLRAllocator>::__variant4(x) => {
                self.__variant4.push_value(x)?;
                5
            }
            __Data::<__RustyLRAllocator>::__variant5(x) => {
                self.__variant5.push_value(x)?;
                6
            }
            __Data::<__RustyLRAllocator>::__variant6(x) => {
                self.__variant6.push_value(x)?;
                7
            }
            __Data::<__RustyLRAllocator>::__variant7(x) => {
                self.__variant7.push_value(x)?;
                8
            }
            __Data::<__RustyLRAllocator>::__variant8(x) => {
                self.__variant8.push_value(x)?;
                9
            }
            __Data::<__RustyLRAllocator>::__variant9(x) => {
                self.__variant9.push_value(x)?;
                10
            }
            __Data::<__RustyLRAllocator>::__variant10(x) => {
                self.__variant10.push_value(x)?;
                11
            }
            __Data::<__RustyLRAllocator>::__variant11(x) => {
                self.__variant11.push_value(x)?;
                12
            }
            __Data::<__RustyLRAllocator>::__variant12(x) => {
                self.__variant12.push_value(x)?;
                13
            }
            __Data::<__RustyLRAllocator>::Empty => 0,
            __Data::<__RustyLRAllocator>::__Allocator(never, _) => match never {}
        };
        let _ = tag;
        Ok(())
    }
    #[inline(always)]
    fn __tag<I: ::rusty_lr::parser::table::Index>(
        &self,
        states: &[I],
        i: usize,
    ) -> usize {
        let kinds: &[u16] = &[
            0u16, 0u16, 512u16, 0u16, 257u16, 1u16, 4u16, 8u16, 0u16, 4u16, 8u16, 0u16,
            0u16, 1u16, 1u16, 9u16, 0u16, 0u16, 1u16, 0u16, 1u16, 1u16, 9u16, 0u16, 1u16,
            0u16, 1u16, 1u16, 0u16, 7u16, 0u16, 7u16, 0u16, 7u16, 0u16, 7u16, 0u16, 7u16,
            13u16, 0u16, 7u16, 13u16, 0u16, 7u16, 0u16, 7u16, 0u16, 0u16, 7u16, 0u16,
            7u16, 11u16, 0u16, 6u16, 7u16, 0u16, 5u16, 6u16, 5u16, 0u16, 5u16, 0u16,
            5u16, 5u16, 12u16, 5u16, 0u16, 0u16, 1u16, 10u16, 1u16, 266u16, 0u16, 2u16,
            0u16, 3u16, 2u16, 3u16,
        ];
        let state = states[i].into_usize();
        let kind = kinds[state];
        if kind > 255 && i > 0 && states[i - 1].into_usize() == state {
            ((kind >> 8) - 1) as usize
        } else {
            (kind & 255) as usize
        }
    }
}
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::PayloadStack<__Data<__RustyLRAllocator>>
for __Payloads<__RustyLRAllocator> {
    fn snapshot<I: ::rusty_lr::parser::table::Index>(
        &self,
        states: &[I],
        dst: &mut Vec<__Data<__RustyLRAllocator>, __RustyLRAllocator>,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        #[allow(unused_imports)]
        use ::rusty_lr::parser::allocation::Ordinary as _;
        let mut __column_0 = 0usize;
        let mut __column_1 = 0usize;
        let mut __column_2 = 0usize;
        let mut __column_3 = 0usize;
        let mut __column_4 = 0usize;
        let mut __column_5 = 0usize;
        let mut __column_6 = 0usize;
        let mut __column_7 = 0usize;
        let mut __column_8 = 0usize;
        let mut __column_9 = 0usize;
        let mut __column_10 = 0usize;
        let mut __column_11 = 0usize;
        let mut __column_12 = 0usize;
        dst.try_reserve(states.len())?;
        for i in 0..states.len() {
            let value = match self.__tag(states, i) {
                0 => __Data::<__RustyLRAllocator>::Empty,
                1 => {
                    let __value = &self.__terminals[__column_0];
                    __column_0 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__terminals(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                2 => {
                    let __value = &self.__variant1[__column_1];
                    __column_1 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant1(
                        ::rusty_lr::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                3 => {
                    let __value = &self.__variant2[__column_2];
                    __column_2 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant2(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                4 => {
                    let __value = &self.__variant3[__column_3];
                    __column_3 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant3((
                        (&::rusty_lr::parser::allocation::Leaf(&(__value).0))
                            .copy_value()?,
                        (&::rusty_lr::parser::allocation::Leaf(&(__value).1))
                            .copy_value()?,
                    ))
                }
                5 => {
                    let __value = &self.__variant4[__column_4];
                    __column_4 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant4(
                        ::rusty_lr::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                6 => {
                    let __value = &self.__variant5[__column_5];
                    __column_5 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant5(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                7 => {
                    let __value = &self.__variant6[__column_6];
                    __column_6 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant6(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                8 => {
                    let __value = &self.__variant7[__column_7];
                    __column_7 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant7(
                        ::rusty_lr::parser::allocation::copy_list(
                            __value,
                            |__item| Ok((
                                (&::rusty_lr::parser::allocation::Leaf(&(__item).0))
                                    .copy_value()?,
                                (&::rusty_lr::parser::allocation::Leaf(&(__item).1))
                                    .copy_value()?,
                            )),
                        )?,
                    )
                }
                9 => {
                    let __value = &self.__variant8[__column_8];
                    __column_8 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant8(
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
                10 => {
                    let __value = &self.__variant9[__column_9];
                    __column_9 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant9(
                        ::rusty_lr::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                11 => {
                    let __value = &self.__variant10[__column_10];
                    __column_10 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant10(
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
                12 => {
                    let __value = &self.__variant11[__column_11];
                    __column_11 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant11(
                        match __value {
                            Some(__item) => {
                                Some(
                                    ::rusty_lr::parser::allocation::copy_list(
                                        __item,
                                        |__item| Ok(
                                            (&::rusty_lr::parser::allocation::Leaf(__item))
                                                .copy_value()?,
                                        ),
                                    )?,
                                )
                            }
                            None => None,
                        },
                    )
                }
                13 => {
                    let __value = &self.__variant12[__column_12];
                    __column_12 += 1;
                    __Data::<
                        __RustyLRAllocator,
                    >::__variant12(
                        ::rusty_lr::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                _ => unreachable!(),
            };
            dst.push(value);
        }
        Ok(())
    }
    fn debug_name<I: ::rusty_lr::parser::table::Index>(
        &self,
        states: &[I],
        i: usize,
    ) -> &'static str {
        [
            "Empty",
            stringify!(__terminals),
            stringify!(__variant1),
            stringify!(__variant2),
            stringify!(__variant3),
            stringify!(__variant4),
            stringify!(__variant5),
            stringify!(__variant6),
            stringify!(__variant7),
            stringify!(__variant8),
            stringify!(__variant9),
            stringify!(__variant10),
            stringify!(__variant11),
            stringify!(__variant12),
        ][self.__tag(states, i)]
    }
    #[inline(always)]
    fn store(
        &mut self,
        v: __Data<__RustyLRAllocator>,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        self.push_value(v)
    }
    fn new_in(allocator: __RustyLRAllocator) -> Self {
        Self {
            allocator,
            __terminals: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant1: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant2: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant3: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant4: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant5: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant6: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant7: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant8: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant9: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant10: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant11: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
            __variant12: ::rusty_lr::parser::semantic_value::Column::empty_in(allocator),
        }
    }
    #[inline(always)]
    fn shift(
        &mut self,
        term: AstToken,
        push: bool,
        allocator: __RustyLRAllocator,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        if push {
            self.__terminals.push_value(term)?;
        } else {}
        Ok(())
    }
    fn take(&mut self) -> Option<__Data<__RustyLRAllocator>> {
        unreachable!("implicit payloads require the state stack")
    }
    fn restore<I: ::rusty_lr::parser::table::Index>(
        &mut self,
        states: &[I],
        values: &mut Vec<__Data<__RustyLRAllocator>, __RustyLRAllocator>,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        values.try_reserve(states.len())?;
        for i in (0..states.len()).rev() {
            let tag = self.__tag(states, i);
            values
                .push(
                    match tag {
                        1 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__terminals(self.__terminals.pop().unwrap())
                        }
                        2 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant1(self.__variant1.pop().unwrap())
                        }
                        3 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant2(self.__variant2.pop().unwrap())
                        }
                        4 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant3(self.__variant3.pop().unwrap())
                        }
                        5 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant4(self.__variant4.pop().unwrap())
                        }
                        6 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant5(self.__variant5.pop().unwrap())
                        }
                        7 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant6(self.__variant6.pop().unwrap())
                        }
                        8 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant7(self.__variant7.pop().unwrap())
                        }
                        9 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant8(self.__variant8.pop().unwrap())
                        }
                        10 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant9(self.__variant9.pop().unwrap())
                        }
                        11 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant10(self.__variant10.pop().unwrap())
                        }
                        12 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant11(self.__variant11.pop().unwrap())
                        }
                        13 => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__variant12(self.__variant12.pop().unwrap())
                        }
                        0 => __Data::<__RustyLRAllocator>::Empty,
                        _ => unreachable!(),
                    },
                );
        }
        values.reverse();
        Ok(())
    }
    #[inline(always)]
    fn has_runs(&self) -> bool {
        true
    }
    #[inline(always)]
    fn run<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        &mut self,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut state = states.last().unwrap().into_usize();
        let mut loc = Vec::new_in(self.allocator);
        let mut first = look.take();
        let mut alternate = true;
        let mut grouped = false;
        'shift: loop {
            let Some((mut sym, mut loc0, mut class)) = first
                .take()
                .or_else(|| {
                    input
                        .next()
                        .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c))
                }) else { break };
            if matches!(state, 24usize | 26usize | 27usize)
                && matches!(class, 20usize | 21usize | 22usize | 23usize)
            {
                *look = Some((sym, loc0, class));
                __Data::<
                    __RustyLRAllocator,
                >::__open_pair(
                    self,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                )?;
                state = states.last().unwrap().into_usize();
                let Some(current) = look.take() else { break };
                (sym, loc0, class) = current;
            }
            if matches!(state, 24usize | 26usize | 27usize)
                && matches!(class, 20usize | 21usize | 22usize | 23usize)
                && states.len() >= 4
                && matches!(
                    states[states.len() - 2].into_usize(), 30usize | 32usize | 34usize |
                    36usize
                )
            {
                *look = Some((sym, loc0, class));
                __Data::<
                    __RustyLRAllocator,
                >::__mixed_cycle_5(
                    self,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    &mut alternate,
                    &mut grouped,
                )?;
                state = states.last().unwrap().into_usize();
                let Some(current) = look.take() else { break };
                (sym, loc0, class) = current;
            }
            let dest = loop {
                state = match state {
                    1usize => {
                        match class {
                            0usize => break 2usize,
                            5usize => break 66usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    2usize => {
                        if class != 6usize {
                            *look = Some((sym, loc0, class));
                            return Ok(());
                        }
                        let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                            unreachable!()
                        };
                        self.shift(t, true, self.allocator)?;
                        states.push_value(I::from_usize_unchecked(2usize))?;
                        *consumed += 1;
                        let Some((t, l, c)) = input.next() else { return Ok(()) };
                        if c != 9usize {
                            *look = Some((
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                            return Ok(());
                        }
                        self.shift(t, false, self.allocator)?;
                        states.push_value(I::from_usize_unchecked(3usize))?;
                        *consumed += 1;
                        state = 3usize;
                        continue 'shift;
                    }
                    3usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                continue 'shift;
                            }
                            10usize => {
                                let bottom = 3usize;
                                let goto = 32778usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    24usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    4usize => {
                        if class != 17usize {
                            *look = Some((sym, loc0, class));
                            return Ok(());
                        }
                        let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                            unreachable!()
                        };
                        self.shift(t, false, self.allocator)?;
                        states.push_value(I::from_usize_unchecked(4usize))?;
                        *consumed += 1;
                        let Some((t, l, c)) = input.next() else { return Ok(()) };
                        if c != 6usize {
                            *look = Some((
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                            return Ok(());
                        }
                        self.shift(t, true, self.allocator)?;
                        states.push_value(I::from_usize_unchecked(5usize))?;
                        *consumed += 1;
                        state = 5usize;
                        continue 'shift;
                    }
                    5usize => {
                        match class {
                            10usize | 15usize => {
                                let depth = states.len() - 3usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 2usize];
                                let dest = (goto & 0x7fff) as usize;
                                if bottom == 3usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__start_list_3_21(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states[depth] = I::from_usize_unchecked(7usize);
                                    states.truncate(depth + 1);
                                    state = 7usize;
                                    continue;
                                }
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    3usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    6usize => {
                        match class {
                            10usize | 15usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 3usize;
                                let goto = 32775usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    21usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    7usize => {
                        match class {
                            15usize => break 8usize,
                            10usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 3usize;
                                let goto = 32778usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    23usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    8usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                continue 'shift;
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    9usize => {
                        match class {
                            10usize | 15usize => {
                                let depth = states.len() - 3usize;
                                let bottom = 3usize;
                                let goto = 32775usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    22usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    10usize => {
                        match class {
                            10usize => break 11usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    11usize => {
                        match class {
                            18usize => break 12usize,
                            11usize => {
                                let bottom = 11usize;
                                let goto = 32783usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    27usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    12usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(13usize))?;
                                state = 13usize;
                                continue 'shift;
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    13usize => {
                        match class {
                            11usize => {
                                let depth = states.len() - 2usize;
                                let bottom = 11usize;
                                let goto = 32782usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    25usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    14usize => {
                        match class {
                            11usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 11usize;
                                let goto = 32783usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    26usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    15usize => {
                        match class {
                            11usize => break 16usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    16usize => {
                        match class {
                            1usize => break 17usize,
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            2usize => break 47usize,
                            4usize => break 49usize,
                            12usize => {
                                let bottom = 16usize;
                                let goto = 32826usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    58usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    17usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(18usize))?;
                                state = 18usize;
                                continue 'shift;
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    18usize => {
                        match class {
                            17usize => break 19usize,
                            19usize => {
                                let bottom = 18usize;
                                let goto = 32790usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    61usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    19usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(20usize))?;
                                state = 20usize;
                                continue 'shift;
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    20usize => {
                        match class {
                            19usize => {
                                let depth = states.len() - 2usize;
                                let bottom = 18usize;
                                let goto = 32789usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    59usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    21usize => {
                        match class {
                            19usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 18usize;
                                let goto = 32790usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    60usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    22usize => {
                        match class {
                            19usize => break 23usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    23usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    24usize => {
                        match class {
                            9usize => break 25usize,
                            10usize | 11usize | 15usize | 16usize | 20usize | 21usize
                            | 22usize | 23usize => {
                                let depth = states.len() - 1usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 5usize];
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    14usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    25usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            10usize => {
                                let bottom = 25usize;
                                let goto = 32809usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    70usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    26usize => {
                        match class {
                            10usize | 11usize | 15usize | 16usize | 20usize | 21usize
                            | 22usize | 23usize => {
                                let depth = states.len() - 1usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 5usize];
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    15usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    27usize => {
                        match class {
                            10usize | 11usize | 15usize | 16usize | 20usize | 21usize
                            | 22usize | 23usize => {
                                let depth = states.len() - 1usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 5usize];
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    16usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    28usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    29usize => {
                        match class {
                            20usize => break 30usize,
                            22usize => break 32usize,
                            23usize => break 34usize,
                            21usize => break 36usize,
                            10usize | 15usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 25usize;
                                let goto = 32806usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    67usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    30usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    31usize => {
                        match class {
                            22usize => break 32usize,
                            23usize => break 34usize,
                            10usize | 11usize | 15usize | 16usize | 20usize
                            | 21usize => {
                                let depth = states.len() - 3usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 5usize];
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    9usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    32usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    33usize => {
                        match class {
                            10usize | 11usize | 15usize | 16usize | 20usize | 21usize
                            | 22usize | 23usize => {
                                let depth = states.len() - 3usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 5usize];
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    11usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    34usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    35usize => {
                        match class {
                            10usize | 11usize | 15usize | 16usize | 20usize | 21usize
                            | 22usize | 23usize => {
                                let depth = states.len() - 3usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 5usize];
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    12usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    36usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    37usize => {
                        match class {
                            22usize => break 32usize,
                            23usize => break 34usize,
                            10usize | 11usize | 15usize | 16usize | 20usize
                            | 21usize => {
                                let depth = states.len() - 3usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 5usize];
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    10usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    38usize => {
                        match class {
                            15usize => break 39usize,
                            10usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 25usize;
                                let goto = 32809usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    69usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    39usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    40usize => {
                        match class {
                            20usize => break 30usize,
                            22usize => break 32usize,
                            23usize => break 34usize,
                            21usize => break 36usize,
                            10usize | 15usize => {
                                let depth = states.len() - 3usize;
                                let bottom = 25usize;
                                let goto = 32806usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    68usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    41usize => {
                        match class {
                            10usize => break 42usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    42usize => {
                        match class {
                            10usize | 11usize | 15usize | 16usize | 20usize | 21usize
                            | 22usize | 23usize => {
                                let depth = states.len() - 4usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 5usize];
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    13usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    43usize => {
                        match class {
                            20usize => break 30usize,
                            22usize => break 32usize,
                            23usize => break 34usize,
                            21usize => break 36usize,
                            10usize => break 44usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    44usize => {
                        match class {
                            10usize | 11usize | 15usize | 16usize | 20usize | 21usize
                            | 22usize | 23usize => {
                                let depth = states.len() - 3usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 5usize];
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    17usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    45usize => {
                        match class {
                            20usize => break 30usize,
                            22usize => break 32usize,
                            23usize => break 34usize,
                            21usize => break 36usize,
                            16usize => break 46usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    46usize => {
                        match class {
                            1usize | 2usize | 4usize | 6usize | 7usize | 8usize | 9usize
                            | 12usize => {
                                let depth = states.len() - 6usize;
                                let bottom = states[depth - 1].into_usize();
                                if bottom == 16usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__start_list_5_55(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states[depth] = I::from_usize_unchecked(56usize);
                                    states.truncate(depth + 1);
                                    state = 56usize;
                                    continue;
                                }
                                if bottom == 56usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__append_5_56(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states.truncate(depth);
                                    state = bottom;
                                    continue;
                                }
                                unreachable!()
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    47usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    48usize => {
                        match class {
                            11usize => break 16usize,
                            20usize => break 30usize,
                            22usize => break 32usize,
                            23usize => break 34usize,
                            21usize => break 36usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    49usize => {
                        match class {
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            16usize => {
                                let bottom = 49usize;
                                let goto = 32819usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    63usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    50usize => {
                        match class {
                            20usize => break 30usize,
                            22usize => break 32usize,
                            23usize => break 34usize,
                            21usize => break 36usize,
                            16usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 49usize;
                                let goto = 32819usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    62usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    51usize => {
                        match class {
                            16usize => break 52usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    52usize => {
                        match class {
                            1usize | 2usize | 4usize | 6usize | 7usize | 8usize | 9usize
                            | 12usize => {
                                let depth = states.len() - 3usize;
                                let bottom = states[depth - 1].into_usize();
                                if bottom == 16usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__start_list_6_55(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states[depth] = I::from_usize_unchecked(56usize);
                                    states.truncate(depth + 1);
                                    state = 56usize;
                                    continue;
                                }
                                if bottom == 56usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__append_6_56(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states.truncate(depth);
                                    state = bottom;
                                    continue;
                                }
                                unreachable!()
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    53usize => {
                        match class {
                            1usize | 2usize | 4usize | 6usize | 7usize | 8usize | 9usize
                            | 12usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 16usize;
                                let goto = 32824usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    55usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    54usize => {
                        match class {
                            20usize => break 30usize,
                            22usize => break 32usize,
                            23usize => break 34usize,
                            21usize => break 36usize,
                            16usize => break 55usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    55usize => {
                        match class {
                            1usize | 2usize | 4usize | 6usize | 7usize | 8usize | 9usize
                            | 12usize => {
                                let depth = states.len() - 2usize;
                                let bottom = states[depth - 1].into_usize();
                                if bottom == 16usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__start_list_8_55(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states[depth] = I::from_usize_unchecked(56usize);
                                    states.truncate(depth + 1);
                                    state = 56usize;
                                    continue;
                                }
                                if bottom == 56usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__append_8_56(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states.truncate(depth);
                                    state = bottom;
                                    continue;
                                }
                                unreachable!()
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    56usize => {
                        match class {
                            1usize => break 17usize,
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                state = 24usize;
                                continue 'shift;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(26usize))?;
                                state = 26usize;
                                continue 'shift;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                state = 27usize;
                                continue 'shift;
                            }
                            9usize => break 28usize,
                            2usize => break 47usize,
                            4usize => break 49usize,
                            12usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 16usize;
                                let goto = 32826usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    57usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    57usize => {
                        match class {
                            1usize | 2usize | 4usize | 6usize | 7usize | 8usize | 9usize
                            | 12usize => {
                                let depth = states.len() - 2usize;
                                let bottom = 16usize;
                                let goto = 32824usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    56usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    58usize => {
                        match class {
                            12usize => break 59usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    59usize => {
                        match class {
                            0usize | 1usize | 2usize | 3usize | 4usize | 5usize | 6usize
                            | 7usize | 8usize | 9usize | 12usize => {
                                let depth = states.len() - 3usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 3usize];
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    4usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    60usize => {
                        match class {
                            3usize => break 61usize,
                            1usize | 2usize | 4usize | 6usize | 7usize | 8usize | 9usize
                            | 12usize => {
                                let bottom = 60usize;
                                let goto = 32832usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    66usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    61usize => {
                        match class {
                            11usize => break 16usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    62usize => {
                        match class {
                            1usize | 2usize | 4usize | 6usize | 7usize | 8usize | 9usize
                            | 12usize => {
                                let depth = states.len() - 2usize;
                                let bottom = 60usize;
                                let goto = 32831usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    64usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    63usize => {
                        match class {
                            1usize | 2usize | 4usize | 6usize | 7usize | 8usize | 9usize
                            | 12usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 60usize;
                                let goto = 32832usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    65usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    64usize => {
                        match class {
                            1usize | 2usize | 4usize | 6usize | 7usize | 8usize | 9usize
                            | 12usize => {
                                let depth = states.len() - 4usize;
                                let bottom = states[depth - 1].into_usize();
                                if bottom == 16usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__start_list_7_55(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states[depth] = I::from_usize_unchecked(56usize);
                                    states.truncate(depth + 1);
                                    state = 56usize;
                                    continue;
                                }
                                if bottom == 56usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__append_7_56(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states.truncate(depth);
                                    state = bottom;
                                    continue;
                                }
                                unreachable!()
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    65usize => {
                        match class {
                            0usize | 5usize => {
                                let depth = states.len() - 7usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 1usize];
                                let dest = (goto & 0x7fff) as usize;
                                if bottom == 1usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__start_list_1_18(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states[depth] = I::from_usize_unchecked(76usize);
                                    states.truncate(depth + 1);
                                    state = 76usize;
                                    continue;
                                }
                                if bottom == 76usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__append_1_19(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states.truncate(depth);
                                    state = bottom;
                                    continue;
                                }
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    1usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    66usize => {
                        match class {
                            13usize => break 67usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    67usize => {
                        match class {
                            0usize | 1usize | 2usize | 3usize | 4usize | 5usize | 6usize
                            | 7usize | 8usize | 9usize | 10usize | 11usize | 12usize
                            | 13usize | 15usize | 16usize | 17usize | 18usize | 19usize
                            | 20usize | 21usize | 22usize | 23usize | 24usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(68usize))?;
                                state = 68usize;
                                continue 'shift;
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    68usize => {
                        match class {
                            0usize | 1usize | 2usize | 3usize | 4usize | 5usize | 6usize
                            | 7usize | 8usize | 9usize | 10usize | 11usize | 12usize
                            | 13usize | 14usize | 15usize | 16usize | 17usize | 18usize
                            | 19usize | 20usize | 21usize | 22usize | 23usize
                            | 24usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 67usize;
                                let goto = 32837usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    52usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    69usize => {
                        match class {
                            0usize | 1usize | 2usize | 3usize | 4usize | 5usize | 6usize
                            | 7usize | 8usize | 9usize | 10usize | 11usize | 12usize
                            | 13usize | 15usize | 16usize | 17usize | 18usize | 19usize
                            | 20usize | 21usize | 22usize | 23usize | 24usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                                    unreachable!()
                                };
                                *consumed += 1;
                                self.shift(t, true, self.allocator)?;
                                states.push_value(I::from_usize_unchecked(70usize))?;
                                state = 70usize;
                                continue 'shift;
                            }
                            14usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 67usize;
                                let goto = 32839usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    54usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    70usize => {
                        match class {
                            0usize | 1usize | 2usize | 3usize | 4usize | 5usize | 6usize
                            | 7usize | 8usize | 9usize | 10usize | 11usize | 12usize
                            | 13usize | 14usize | 15usize | 16usize | 17usize | 18usize
                            | 19usize | 20usize | 21usize | 22usize | 23usize
                            | 24usize => {
                                let depth = states.len() - 2usize;
                                let bottom = 67usize;
                                let goto = 32837usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    53usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    71usize => {
                        if class != 14usize {
                            *look = Some((sym, loc0, class));
                            return Ok(());
                        }
                        let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else {
                            unreachable!()
                        };
                        self.shift(t, false, self.allocator)?;
                        states.push_value(I::from_usize_unchecked(71usize))?;
                        *consumed += 1;
                        let Some((t, l, c)) = input.next() else { return Ok(()) };
                        if c != 16usize {
                            *look = Some((
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                            return Ok(());
                        }
                        self.shift(t, false, self.allocator)?;
                        states.push_value(I::from_usize_unchecked(72usize))?;
                        *consumed += 1;
                        state = 72usize;
                        continue 'shift;
                    }
                    72usize => {
                        match class {
                            0usize | 5usize => {
                                let depth = states.len() - 5usize;
                                let bottom = states[depth - 1].into_usize();
                                let goto = tables
                                    .gotos[bottom * tables.goto_width + 1usize];
                                let dest = (goto & 0x7fff) as usize;
                                if bottom == 1usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__start_list_2_18(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states[depth] = I::from_usize_unchecked(76usize);
                                    states.truncate(depth + 1);
                                    state = 76usize;
                                    continue;
                                }
                                if bottom == 76usize {
                                    if let Err(e) = __Data::<
                                        __RustyLRAllocator,
                                    >::__append_2_19(
                                        self,
                                        &mut loc,
                                        &sym,
                                        user,
                                        &mut Default::default(),
                                    ) {
                                        *look = Some((sym, loc0, class));
                                        return Err(e.at(bottom));
                                    }
                                    states.truncate(depth);
                                    state = bottom;
                                    continue;
                                }
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    2usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    75usize => {
                        match class {
                            0usize | 5usize => {
                                let depth = states.len() - 1usize;
                                let bottom = 1usize;
                                let goto = 32844usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    18usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    76usize => {
                        match class {
                            0usize => break 2usize,
                            5usize => break 66usize,
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    77usize => {
                        match class {
                            0usize | 5usize => {
                                let depth = states.len() - 2usize;
                                let bottom = 1usize;
                                let goto = 32844usize;
                                let dest = (goto & 0x7fff) as usize;
                                if let Err(e) = __Data::<
                                    __RustyLRAllocator,
                                >::__dispatch(
                                    self,
                                    &mut loc,
                                    goto & 0x8000 != 0,
                                    19usize,
                                    &sym,
                                    user,
                                    &mut Default::default(),
                                ) {
                                    *look = Some((sym, loc0, class));
                                    return Err(e.at(bottom));
                                }
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((sym, loc0, class));
                                return Ok(());
                            }
                        }
                    }
                    _ => {
                        *look = Some((sym, loc0, class));
                        return Ok(());
                    }
                };
            };
            let ::rusty_lr::TerminalSymbol::Terminal(t) = sym else { unreachable!() };
            *consumed += 1;
            self.shift(t, false, self.allocator)?;
            state = dest;
            states.push_value(I::from_usize_unchecked(dest))?;
        }
        Ok(())
    }
    #[inline(always)]
    fn reduce(
        &mut self,
        loc: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        push: bool,
        id: usize,
        t: &::rusty_lr::TerminalSymbol<AstToken>,
        u: &mut (),
        l: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        __Data::<__RustyLRAllocator>::__dispatch(self, loc, push, id, t, u, l)
    }
}
#[allow(
    unused_braces,
    unused_parens,
    unused_variables,
    unused_mut,
    non_snake_case,
    unreachable_patterns
)]
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> __Data<__RustyLRAllocator> {
    #[inline(always)]
    fn __combine_9(
        mut a: AstExpr<__RustyLRAllocator>,
        mut b: AstExpr<__RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<AstExpr<__RustyLRAllocator>, ::rusty_lr::DefaultReduceActionError> {
        Ok({ AstExpr::BinOp(b'+', Box::new(a), Box::new(b)) })
    }
    #[inline(always)]
    fn __combine_10(
        mut a: AstExpr<__RustyLRAllocator>,
        mut b: AstExpr<__RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<AstExpr<__RustyLRAllocator>, ::rusty_lr::DefaultReduceActionError> {
        Ok({ AstExpr::BinOp(b'-', Box::new(a), Box::new(b)) })
    }
    #[inline(always)]
    fn __combine_11(
        mut a: AstExpr<__RustyLRAllocator>,
        mut b: AstExpr<__RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<AstExpr<__RustyLRAllocator>, ::rusty_lr::DefaultReduceActionError> {
        Ok({ AstExpr::BinOp(b'*', Box::new(a), Box::new(b)) })
    }
    #[inline(always)]
    fn __combine_12(
        mut a: AstExpr<__RustyLRAllocator>,
        mut b: AstExpr<__RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<AstExpr<__RustyLRAllocator>, ::rusty_lr::DefaultReduceActionError> {
        Ok({ AstExpr::BinOp(b'/', Box::new(a), Box::new(b)) })
    }
    #[inline(always)]
    fn __atom_14(
        mut name: AstToken,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<AstExpr<__RustyLRAllocator>, ::rusty_lr::DefaultReduceActionError> {
        Ok({
            let AstToken::Ident(name) = name else { unreachable!() };
            AstExpr::Ident(name)
        })
    }
    #[inline(always)]
    fn __atom_15(
        mut s: AstToken,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<AstExpr<__RustyLRAllocator>, ::rusty_lr::DefaultReduceActionError> {
        Ok({
            let AstToken::StrLit(s) = s else { unreachable!() };
            AstExpr::StrLit(s)
        })
    }
    #[inline(always)]
    fn __atom_16(
        mut n: AstToken,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<AstExpr<__RustyLRAllocator>, ::rusty_lr::DefaultReduceActionError> {
        Ok({
            let AstToken::Int(n) = n else { unreachable!() };
            AstExpr::Int(n)
        })
    }
    #[inline(always)]
    fn __binary_new(
        __rustylr_tag: u8,
        a: AstExpr<__RustyLRAllocator>,
        b: AstExpr<__RustyLRAllocator>,
    ) -> AstExpr<__RustyLRAllocator> {
        AstExpr::BinOp(__rustylr_tag, Box::new(a), Box::new(b))
    }
    #[inline(always)]
    fn __binary_dispatch(
        op: usize,
        a: AstExpr<__RustyLRAllocator>,
        b: AstExpr<__RustyLRAllocator>,
    ) -> AstExpr<__RustyLRAllocator> {
        let tag = match op {
            20usize => b'+',
            21usize => b'-',
            22usize => b'*',
            23usize => b'/',
            _ => unreachable!(),
        };
        Self::__binary_new(tag, a, b)
    }
    #[inline(never)]
    fn __repeat_31<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_14(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_9(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 6usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_30<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_15(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_9(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 7usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_29<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_16(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_9(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 8usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_28<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_14(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((32usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_11(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 6usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_27<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_15(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((32usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_11(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 7usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_26<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_16(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((32usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_11(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 8usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_25<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_14(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((34usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_12(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 6usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_24<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_15(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((34usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_12(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 7usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_23<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_16(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((34usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_12(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 8usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_22<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_14(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_10(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 6usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_21<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_15(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_10(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 7usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __repeat_20<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
        class: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let term = &look.as_ref().unwrap().0;
            let next = __Data::<
                __RustyLRAllocator,
            >::__atom_16(current, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_10(acc, next, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            let Some((token, loc, c)) = input.next() else {
                states.pop();
                break;
            };
            if c != 8usize {
                states.pop();
                *look = Some((::rusty_lr::TerminalSymbol::Terminal(token), loc, c));
                break;
            }
            *consumed += 1;
            let Some((t, l, c)) = input.next() else {
                stack.__terminals.push_value(token)?;
                break;
            };
            *look = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if c != class {
                stack.__terminals.push_value(token)?;
                break;
            }
            current = token;
        }
        stack.__variant6.push_value(acc)?;
        Ok(())
    }
    #[inline(never)]
    fn __alternate_15<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_14(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 6usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                    states.push_value(I::from_usize_unchecked(32usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 20usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                states.push_value(I::from_usize_unchecked(32usize))?;
                states.push_value(I::from_usize_unchecked(24usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_14(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((32usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_11(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_9(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 6usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 22usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_14<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_15(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 7usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                    states.push_value(I::from_usize_unchecked(32usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 20usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                states.push_value(I::from_usize_unchecked(32usize))?;
                states.push_value(I::from_usize_unchecked(26usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_15(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((32usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_11(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_9(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 7usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 22usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_13<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_16(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 8usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                    states.push_value(I::from_usize_unchecked(32usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 20usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                states.push_value(I::from_usize_unchecked(32usize))?;
                states.push_value(I::from_usize_unchecked(27usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_16(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((32usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_11(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_9(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 8usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 22usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_12<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_14(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 6usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                    states.push_value(I::from_usize_unchecked(34usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 20usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                states.push_value(I::from_usize_unchecked(34usize))?;
                states.push_value(I::from_usize_unchecked(24usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_14(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((34usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_12(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_9(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 6usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 23usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_11<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_15(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 7usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                    states.push_value(I::from_usize_unchecked(34usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 20usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                states.push_value(I::from_usize_unchecked(34usize))?;
                states.push_value(I::from_usize_unchecked(26usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_15(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((34usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_12(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_9(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 7usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 23usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_10<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_16(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 8usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                    states.push_value(I::from_usize_unchecked(34usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 20usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(31usize);
                states.push_value(I::from_usize_unchecked(34usize))?;
                states.push_value(I::from_usize_unchecked(27usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_16(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((34usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_12(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((30usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_9(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 8usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 23usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_9<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_14(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 6usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                    states.push_value(I::from_usize_unchecked(32usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 21usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                states.push_value(I::from_usize_unchecked(32usize))?;
                states.push_value(I::from_usize_unchecked(24usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_14(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((32usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_11(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_10(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 6usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 22usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_8<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_15(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 7usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                    states.push_value(I::from_usize_unchecked(32usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 21usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                states.push_value(I::from_usize_unchecked(32usize))?;
                states.push_value(I::from_usize_unchecked(26usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_15(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((32usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_11(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_10(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 7usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 22usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_7<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_16(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 8usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                    states.push_value(I::from_usize_unchecked(32usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 21usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                states.push_value(I::from_usize_unchecked(32usize))?;
                states.push_value(I::from_usize_unchecked(27usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_16(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((32usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_11(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_10(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 8usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 22usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_6<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_14(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 6usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                    states.push_value(I::from_usize_unchecked(34usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 21usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                states.push_value(I::from_usize_unchecked(34usize))?;
                states.push_value(I::from_usize_unchecked(24usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_14(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((34usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_12(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_10(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 6usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 23usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_5<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_15(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 7usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                    states.push_value(I::from_usize_unchecked(34usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 21usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                states.push_value(I::from_usize_unchecked(34usize))?;
                states.push_value(I::from_usize_unchecked(26usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_15(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((34usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_12(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_10(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 7usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 23usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(never)]
    fn __alternate_4<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        base: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut acc = stack.__variant6.pop().unwrap();
        let mut current = stack.__terminals.pop().unwrap();
        loop {
            let lhs = __Data::<
                __RustyLRAllocator,
            >::__atom_16(
                    current,
                    &look.as_ref().unwrap().0,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            *consumed += 1;
            *look = None;
            let rhs = match input.next() {
                Some((t, _, 8usize)) => t,
                other => {
                    *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                    states.push_value(I::from_usize_unchecked(34usize))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__variant6.push_value(lhs)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 21usize))) {
                *states.last_mut().unwrap() = I::from_usize_unchecked(37usize);
                states.push_value(I::from_usize_unchecked(34usize))?;
                states.push_value(I::from_usize_unchecked(27usize))?;
                stack.__variant6.push_value(acc)?;
                stack.__variant6.push_value(lhs)?;
                stack.__terminals.push_value(rhs)?;
                break;
            }
            let term = &look.as_ref().unwrap().0;
            let value = __Data::<
                __RustyLRAllocator,
            >::__atom_16(rhs, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((34usize, e)))?;
            let value = __Data::<
                __RustyLRAllocator,
            >::__combine_12(lhs, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((36usize, e)))?;
            acc = __Data::<
                __RustyLRAllocator,
            >::__combine_10(acc, value, term, user, &mut Default::default())
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
            *consumed += 1;
            *look = None;
            current = match input.next() {
                Some((t, _, 8usize)) => t,
                other => {
                    states.pop();
                    stack.__variant6.push_value(acc)?;
                    *look = other
                        .map(|(t, l, c)| (
                            ::rusty_lr::TerminalSymbol::Terminal(t),
                            l,
                            c,
                        ));
                    break;
                }
            };
            *consumed += 1;
            *look = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
            if !matches!(look, Some((_, _, 23usize))) {
                stack.__variant6.push_value(acc)?;
                stack.__terminals.push_value(current)?;
                break;
            }
        }
        Ok(())
    }
    #[inline(always)]
    fn __open_pair<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let [.., base, atom] = states.as_slice() else { return Ok(()) };
        let (base, atom) = (base.into_usize(), atom.into_usize());
        let dest = tables.gotos[base * tables.goto_width + 5usize] as usize;
        let left = dest & 0x7fff;
        if dest & 0x8000 == 0
            || !matches!(
                left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize | 54usize
            )
        {
            return Ok(());
        }
        let (term, _, op) = look.as_ref().unwrap();
        let op = *op;
        let prior = match op {
            20usize => (30usize, 31usize),
            21usize => (36usize, 37usize),
            22usize => (32usize, 33usize),
            23usize => (34usize, 35usize),
            _ => unreachable!(),
        }
            .0;
        let t = stack.__terminals.pop().unwrap();
        let a = match atom {
            24usize => {
                __Data::<
                    __RustyLRAllocator,
                >::__atom_14(t, term, user, &mut Default::default())
            }
            26usize => {
                __Data::<
                    __RustyLRAllocator,
                >::__atom_15(t, term, user, &mut Default::default())
            }
            27usize => {
                __Data::<
                    __RustyLRAllocator,
                >::__atom_16(t, term, user, &mut Default::default())
            }
            _ => unreachable!(),
        }
            .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
        *states.last_mut().unwrap() = I::from_usize_unchecked(left);
        *look = None;
        *consumed += 1;
        let pair = input.next();
        if let Some((_, _, c)) = pair.as_ref() {
            let state = match *c {
                6usize => 24usize,
                7usize => 26usize,
                8usize => 27usize,
                _ => usize::MAX,
            };
            if state != usize::MAX {
                let t = pair.unwrap().0;
                *consumed += 1;
                *look = input
                    .next()
                    .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
                if let Some((term, _, 10usize | 11usize | 15usize | 16usize)) = look
                    .as_ref()
                {
                    let b = match state {
                        24usize => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__atom_14(t, term, user, &mut Default::default())
                        }
                        26usize => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__atom_15(t, term, user, &mut Default::default())
                        }
                        27usize => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__atom_16(t, term, user, &mut Default::default())
                        }
                        _ => unreachable!(),
                    }
                        .map_err(|e| ::rusty_lr::parser::Failure::Syntax((prior, e)))?;
                    let value = Ok::<
                        _,
                        ::rusty_lr::DefaultReduceActionError,
                    >(__Data::<__RustyLRAllocator>::__binary_dispatch(op, a, b))
                        .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
                    stack.__variant6.push_value(value)?;
                } else {
                    stack.__variant6.push_value(a)?;
                    stack.__terminals.push_value(t)?;
                    states.push_value(I::from_usize_unchecked(prior))?;
                    states.push_value(I::from_usize_unchecked(state))?;
                }
                return Ok(());
            }
        }
        stack.__variant6.push_value(a)?;
        states.push_value(I::from_usize_unchecked(prior))?;
        *look = pair.map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
        Ok(())
    }
    #[inline(never)]
    #[allow(dropping_copy_types)]
    fn __operand_run_15<
        const GROUP: bool,
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        a: AstExpr<__RustyLRAllocator>,
        op: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let shift = |c: usize| match c {
            20usize => (30usize, 31usize),
            21usize => (36usize, 37usize),
            22usize => (32usize, 33usize),
            23usize => (34usize, 35usize),
            _ => unreachable!(),
        };
        let tight = |c: usize| matches!(c, 22usize | 23usize);
        let output = look;
        let mut tmp = output.take();
        let look = &mut tmp;
        let result = (|| {
            let mut a = a;
            let mut op = op;
            let (term, _, class) = look.as_ref().unwrap();
            let mut next = *class;
            let mut b = __Data::<
                __RustyLRAllocator,
            >::__atom_15(
                    stack.__terminals.pop().unwrap(),
                    term,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((shift(op).0, e)))?;
            loop {
                if !tight(op) {
                    while tight(next) {
                        ::core::mem::drop(look.take());
                        *consumed += 1;
                        let (x, after) = match input.next() {
                            Some((t, _, 7usize)) => {
                                *consumed += 1;
                                *look = input
                                    .next()
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                let Some(
                                    (
                                        term,
                                        _,
                                        after @ (10usize | 11usize | 15usize | 16usize | 20usize
                                        | 21usize | 22usize | 23usize),
                                    ),
                                ) = look.as_ref() else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(26usize))?;
                                    __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                                    return Ok(());
                                };
                                let value = __Data::<
                                    __RustyLRAllocator,
                                >::__atom_15(t, term, user, &mut Default::default())
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        shift(next).0,
                                        e,
                                    )))?;
                                (value, *after)
                            }
                            Some((delimiter, _, 9usize)) if GROUP => {
                                ::core::mem::drop(delimiter);
                                *consumed += 1;
                                let pair = input.next();
                                let Some((t, _, 7usize)) = pair else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(28usize))?;
                                    *look = pair
                                        .map(|(t, l, c)| (
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            c,
                                        ));
                                    return Ok(());
                                };
                                *consumed += 1;
                                *look = input
                                    .next()
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                let Some((term, _, inner)) = look
                                    .as_ref()
                                    .filter(|(_, _, c)| {
                                        matches!(* c, 20usize | 21usize | 22usize | 23usize)
                                    }) else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(28usize))?;
                                    states.push_value(I::from_usize_unchecked(26usize))?;
                                    __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                                    return Ok(());
                                };
                                let inner = *inner;
                                let lhs = __Data::<
                                    __RustyLRAllocator,
                                >::__atom_15(t, term, user, &mut Default::default())
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        28usize,
                                        e,
                                    )))?;
                                ::core::mem::drop(look.take());
                                *consumed += 1;
                                let pair = input.next();
                                let Some((t, _, 7usize)) = pair else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(28usize))?;
                                    states.push_value(I::from_usize_unchecked(43usize))?;
                                    states.push_value(I::from_usize_unchecked(shift(inner).0))?;
                                    __Data::<__RustyLRAllocator>::__resume_value(stack, lhs)?;
                                    *look = pair
                                        .map(|(t, l, c)| (
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            c,
                                        ));
                                    return Ok(());
                                };
                                *consumed += 1;
                                *look = input
                                    .next()
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                let Some((term, _, 10usize)) = look.as_ref() else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(28usize))?;
                                    states.push_value(I::from_usize_unchecked(43usize))?;
                                    states.push_value(I::from_usize_unchecked(shift(inner).0))?;
                                    states.push_value(I::from_usize_unchecked(26usize))?;
                                    __Data::<__RustyLRAllocator>::__resume_value(stack, lhs)?;
                                    __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                                    return Ok(());
                                };
                                let rhs = __Data::<
                                    __RustyLRAllocator,
                                >::__atom_15(t, term, user, &mut Default::default())
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        shift(inner).0,
                                        e,
                                    )))?;
                                let child = __Data::<
                                    __RustyLRAllocator,
                                >::__binary_dispatch(inner, lhs, rhs);
                                ::core::mem::drop(look.take());
                                *consumed += 1;
                                *look = input
                                    .next()
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                let Some(
                                    (
                                        _,
                                        _,
                                        after @ (10usize | 11usize | 15usize | 16usize | 20usize
                                        | 21usize | 22usize | 23usize),
                                    ),
                                ) = look.as_ref() else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(28usize))?;
                                    states.push_value(I::from_usize_unchecked(43usize))?;
                                    states.push_value(I::from_usize_unchecked(44usize))?;
                                    __Data::<__RustyLRAllocator>::__resume_value(stack, child)?;
                                    return Ok(());
                                };
                                (child, *after)
                            }
                            other => {
                                __Data::<
                                    __RustyLRAllocator,
                                >::__resume_operand(
                                    stack,
                                    states,
                                    a,
                                    shift(op),
                                    Some((b, shift(next).0)),
                                )?;
                                *look = other
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                return Ok(());
                            }
                        };
                        b = __Data::<__RustyLRAllocator>::__binary_dispatch(next, b, x);
                        next = after;
                    }
                }
                a = __Data::<__RustyLRAllocator>::__binary_dispatch(op, a, b);
                if !matches!(next, 20usize | 21usize | 22usize | 23usize) {
                    stack.__variant6.push_value(a)?;
                    return Ok(());
                }
                op = next;
                *consumed += 1;
                ::core::mem::drop(look.take());
                (b, next) = match input.next() {
                    Some((t, _, 7usize)) => {
                        *consumed += 1;
                        *look = input
                            .next()
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        let Some(
                            (
                                term,
                                _,
                                after @ (10usize | 11usize | 15usize | 16usize | 20usize
                                | 21usize | 22usize | 23usize),
                            ),
                        ) = look.as_ref() else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(26usize))?;
                            __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                            return Ok(());
                        };
                        let value = __Data::<
                            __RustyLRAllocator,
                        >::__atom_15(t, term, user, &mut Default::default())
                            .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                shift(op).0,
                                e,
                            )))?;
                        (value, *after)
                    }
                    Some((delimiter, _, 9usize)) if GROUP => {
                        ::core::mem::drop(delimiter);
                        *consumed += 1;
                        let pair = input.next();
                        let Some((t, _, 7usize)) = pair else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(28usize))?;
                            *look = pair
                                .map(|(t, l, c)| (
                                    ::rusty_lr::TerminalSymbol::Terminal(t),
                                    l,
                                    c,
                                ));
                            return Ok(());
                        };
                        *consumed += 1;
                        *look = input
                            .next()
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        let Some((term, _, inner)) = look
                            .as_ref()
                            .filter(|(_, _, c)| {
                                matches!(* c, 20usize | 21usize | 22usize | 23usize)
                            }) else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(28usize))?;
                            states.push_value(I::from_usize_unchecked(26usize))?;
                            __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                            return Ok(());
                        };
                        let inner = *inner;
                        let lhs = __Data::<
                            __RustyLRAllocator,
                        >::__atom_15(t, term, user, &mut Default::default())
                            .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                28usize,
                                e,
                            )))?;
                        ::core::mem::drop(look.take());
                        *consumed += 1;
                        let pair = input.next();
                        let Some((t, _, 7usize)) = pair else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(28usize))?;
                            states.push_value(I::from_usize_unchecked(43usize))?;
                            states.push_value(I::from_usize_unchecked(shift(inner).0))?;
                            __Data::<__RustyLRAllocator>::__resume_value(stack, lhs)?;
                            *look = pair
                                .map(|(t, l, c)| (
                                    ::rusty_lr::TerminalSymbol::Terminal(t),
                                    l,
                                    c,
                                ));
                            return Ok(());
                        };
                        *consumed += 1;
                        *look = input
                            .next()
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        let Some((term, _, 10usize)) = look.as_ref() else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(28usize))?;
                            states.push_value(I::from_usize_unchecked(43usize))?;
                            states.push_value(I::from_usize_unchecked(shift(inner).0))?;
                            states.push_value(I::from_usize_unchecked(26usize))?;
                            __Data::<__RustyLRAllocator>::__resume_value(stack, lhs)?;
                            __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                            return Ok(());
                        };
                        let rhs = __Data::<
                            __RustyLRAllocator,
                        >::__atom_15(t, term, user, &mut Default::default())
                            .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                shift(inner).0,
                                e,
                            )))?;
                        let child = __Data::<
                            __RustyLRAllocator,
                        >::__binary_dispatch(inner, lhs, rhs);
                        ::core::mem::drop(look.take());
                        *consumed += 1;
                        *look = input
                            .next()
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        let Some(
                            (
                                _,
                                _,
                                after @ (10usize | 11usize | 15usize | 16usize | 20usize
                                | 21usize | 22usize | 23usize),
                            ),
                        ) = look.as_ref() else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(28usize))?;
                            states.push_value(I::from_usize_unchecked(43usize))?;
                            states.push_value(I::from_usize_unchecked(44usize))?;
                            __Data::<__RustyLRAllocator>::__resume_value(stack, child)?;
                            return Ok(());
                        };
                        (child, *after)
                    }
                    other => {
                        __Data::<
                            __RustyLRAllocator,
                        >::__resume_operand(stack, states, a, shift(op), None)?;
                        *look = other
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        return Ok(());
                    }
                };
            }
        })();
        *output = tmp;
        result
    }
    #[inline(never)]
    #[allow(dropping_copy_types)]
    fn __operand_run_16<
        const GROUP: bool,
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        a: AstExpr<__RustyLRAllocator>,
        op: usize,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables: _,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let shift = |c: usize| match c {
            20usize => (30usize, 31usize),
            21usize => (36usize, 37usize),
            22usize => (32usize, 33usize),
            23usize => (34usize, 35usize),
            _ => unreachable!(),
        };
        let tight = |c: usize| matches!(c, 22usize | 23usize);
        let output = look;
        let mut tmp = output.take();
        let look = &mut tmp;
        let result = (|| {
            let mut a = a;
            let mut op = op;
            let (term, _, class) = look.as_ref().unwrap();
            let mut next = *class;
            let mut b = __Data::<
                __RustyLRAllocator,
            >::__atom_16(
                    stack.__terminals.pop().unwrap(),
                    term,
                    user,
                    &mut Default::default(),
                )
                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((shift(op).0, e)))?;
            loop {
                if !tight(op) {
                    while tight(next) {
                        ::core::mem::drop(look.take());
                        *consumed += 1;
                        let (x, after) = match input.next() {
                            Some((t, _, 8usize)) => {
                                *consumed += 1;
                                *look = input
                                    .next()
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                let Some(
                                    (
                                        term,
                                        _,
                                        after @ (10usize | 11usize | 15usize | 16usize | 20usize
                                        | 21usize | 22usize | 23usize),
                                    ),
                                ) = look.as_ref() else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(27usize))?;
                                    __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                                    return Ok(());
                                };
                                let value = __Data::<
                                    __RustyLRAllocator,
                                >::__atom_16(t, term, user, &mut Default::default())
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        shift(next).0,
                                        e,
                                    )))?;
                                (value, *after)
                            }
                            Some((delimiter, _, 9usize)) if GROUP => {
                                ::core::mem::drop(delimiter);
                                *consumed += 1;
                                let pair = input.next();
                                let Some((t, _, 8usize)) = pair else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(28usize))?;
                                    *look = pair
                                        .map(|(t, l, c)| (
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            c,
                                        ));
                                    return Ok(());
                                };
                                *consumed += 1;
                                *look = input
                                    .next()
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                let Some((term, _, inner)) = look
                                    .as_ref()
                                    .filter(|(_, _, c)| {
                                        matches!(* c, 20usize | 21usize | 22usize | 23usize)
                                    }) else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(28usize))?;
                                    states.push_value(I::from_usize_unchecked(27usize))?;
                                    __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                                    return Ok(());
                                };
                                let inner = *inner;
                                let lhs = __Data::<
                                    __RustyLRAllocator,
                                >::__atom_16(t, term, user, &mut Default::default())
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        28usize,
                                        e,
                                    )))?;
                                ::core::mem::drop(look.take());
                                *consumed += 1;
                                let pair = input.next();
                                let Some((t, _, 8usize)) = pair else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(28usize))?;
                                    states.push_value(I::from_usize_unchecked(43usize))?;
                                    states.push_value(I::from_usize_unchecked(shift(inner).0))?;
                                    __Data::<__RustyLRAllocator>::__resume_value(stack, lhs)?;
                                    *look = pair
                                        .map(|(t, l, c)| (
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            c,
                                        ));
                                    return Ok(());
                                };
                                *consumed += 1;
                                *look = input
                                    .next()
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                let Some((term, _, 10usize)) = look.as_ref() else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(28usize))?;
                                    states.push_value(I::from_usize_unchecked(43usize))?;
                                    states.push_value(I::from_usize_unchecked(shift(inner).0))?;
                                    states.push_value(I::from_usize_unchecked(27usize))?;
                                    __Data::<__RustyLRAllocator>::__resume_value(stack, lhs)?;
                                    __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                                    return Ok(());
                                };
                                let rhs = __Data::<
                                    __RustyLRAllocator,
                                >::__atom_16(t, term, user, &mut Default::default())
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        shift(inner).0,
                                        e,
                                    )))?;
                                let child = __Data::<
                                    __RustyLRAllocator,
                                >::__binary_dispatch(inner, lhs, rhs);
                                ::core::mem::drop(look.take());
                                *consumed += 1;
                                *look = input
                                    .next()
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                let Some(
                                    (
                                        _,
                                        _,
                                        after @ (10usize | 11usize | 15usize | 16usize | 20usize
                                        | 21usize | 22usize | 23usize),
                                    ),
                                ) = look.as_ref() else {
                                    __Data::<
                                        __RustyLRAllocator,
                                    >::__resume_operand(
                                        stack,
                                        states,
                                        a,
                                        shift(op),
                                        Some((b, shift(next).0)),
                                    )?;
                                    states.push_value(I::from_usize_unchecked(28usize))?;
                                    states.push_value(I::from_usize_unchecked(43usize))?;
                                    states.push_value(I::from_usize_unchecked(44usize))?;
                                    __Data::<__RustyLRAllocator>::__resume_value(stack, child)?;
                                    return Ok(());
                                };
                                (child, *after)
                            }
                            other => {
                                __Data::<
                                    __RustyLRAllocator,
                                >::__resume_operand(
                                    stack,
                                    states,
                                    a,
                                    shift(op),
                                    Some((b, shift(next).0)),
                                )?;
                                *look = other
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                return Ok(());
                            }
                        };
                        b = __Data::<__RustyLRAllocator>::__binary_dispatch(next, b, x);
                        next = after;
                    }
                }
                a = __Data::<__RustyLRAllocator>::__binary_dispatch(op, a, b);
                if !matches!(next, 20usize | 21usize | 22usize | 23usize) {
                    stack.__variant6.push_value(a)?;
                    return Ok(());
                }
                op = next;
                *consumed += 1;
                ::core::mem::drop(look.take());
                (b, next) = match input.next() {
                    Some((t, _, 8usize)) => {
                        *consumed += 1;
                        *look = input
                            .next()
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        let Some(
                            (
                                term,
                                _,
                                after @ (10usize | 11usize | 15usize | 16usize | 20usize
                                | 21usize | 22usize | 23usize),
                            ),
                        ) = look.as_ref() else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(27usize))?;
                            __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                            return Ok(());
                        };
                        let value = __Data::<
                            __RustyLRAllocator,
                        >::__atom_16(t, term, user, &mut Default::default())
                            .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                shift(op).0,
                                e,
                            )))?;
                        (value, *after)
                    }
                    Some((delimiter, _, 9usize)) if GROUP => {
                        ::core::mem::drop(delimiter);
                        *consumed += 1;
                        let pair = input.next();
                        let Some((t, _, 8usize)) = pair else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(28usize))?;
                            *look = pair
                                .map(|(t, l, c)| (
                                    ::rusty_lr::TerminalSymbol::Terminal(t),
                                    l,
                                    c,
                                ));
                            return Ok(());
                        };
                        *consumed += 1;
                        *look = input
                            .next()
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        let Some((term, _, inner)) = look
                            .as_ref()
                            .filter(|(_, _, c)| {
                                matches!(* c, 20usize | 21usize | 22usize | 23usize)
                            }) else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(28usize))?;
                            states.push_value(I::from_usize_unchecked(27usize))?;
                            __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                            return Ok(());
                        };
                        let inner = *inner;
                        let lhs = __Data::<
                            __RustyLRAllocator,
                        >::__atom_16(t, term, user, &mut Default::default())
                            .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                28usize,
                                e,
                            )))?;
                        ::core::mem::drop(look.take());
                        *consumed += 1;
                        let pair = input.next();
                        let Some((t, _, 8usize)) = pair else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(28usize))?;
                            states.push_value(I::from_usize_unchecked(43usize))?;
                            states.push_value(I::from_usize_unchecked(shift(inner).0))?;
                            __Data::<__RustyLRAllocator>::__resume_value(stack, lhs)?;
                            *look = pair
                                .map(|(t, l, c)| (
                                    ::rusty_lr::TerminalSymbol::Terminal(t),
                                    l,
                                    c,
                                ));
                            return Ok(());
                        };
                        *consumed += 1;
                        *look = input
                            .next()
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        let Some((term, _, 10usize)) = look.as_ref() else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(28usize))?;
                            states.push_value(I::from_usize_unchecked(43usize))?;
                            states.push_value(I::from_usize_unchecked(shift(inner).0))?;
                            states.push_value(I::from_usize_unchecked(27usize))?;
                            __Data::<__RustyLRAllocator>::__resume_value(stack, lhs)?;
                            __Data::<__RustyLRAllocator>::__resume_terminal(stack, t)?;
                            return Ok(());
                        };
                        let rhs = __Data::<
                            __RustyLRAllocator,
                        >::__atom_16(t, term, user, &mut Default::default())
                            .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                shift(inner).0,
                                e,
                            )))?;
                        let child = __Data::<
                            __RustyLRAllocator,
                        >::__binary_dispatch(inner, lhs, rhs);
                        ::core::mem::drop(look.take());
                        *consumed += 1;
                        *look = input
                            .next()
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        let Some(
                            (
                                _,
                                _,
                                after @ (10usize | 11usize | 15usize | 16usize | 20usize
                                | 21usize | 22usize | 23usize),
                            ),
                        ) = look.as_ref() else {
                            __Data::<
                                __RustyLRAllocator,
                            >::__resume_operand(stack, states, a, shift(op), None)?;
                            states.push_value(I::from_usize_unchecked(28usize))?;
                            states.push_value(I::from_usize_unchecked(43usize))?;
                            states.push_value(I::from_usize_unchecked(44usize))?;
                            __Data::<__RustyLRAllocator>::__resume_value(stack, child)?;
                            return Ok(());
                        };
                        (child, *after)
                    }
                    other => {
                        __Data::<
                            __RustyLRAllocator,
                        >::__resume_operand(stack, states, a, shift(op), None)?;
                        *look = other
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        return Ok(());
                    }
                };
            }
        })();
        *output = tmp;
        result
    }
    #[cold]
    #[inline(never)]
    fn __resume_terminal(
        stack: &mut __Payloads<__RustyLRAllocator>,
        t: AstToken,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        stack.__terminals.push_value(t)?;
        Ok(())
    }
    #[cold]
    #[inline(never)]
    fn __resume_value(
        stack: &mut __Payloads<__RustyLRAllocator>,
        value: AstExpr<__RustyLRAllocator>,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        stack.__variant6.push_value(value)?;
        Ok(())
    }
    #[cold]
    #[inline(never)]
    fn __resume_operand<I: ::rusty_lr::parser::table::Index>(
        stack: &mut __Payloads<__RustyLRAllocator>,
        states: &mut Vec<I, __RustyLRAllocator>,
        a: AstExpr<__RustyLRAllocator>,
        op: (usize, usize),
        upper: Option<(AstExpr<__RustyLRAllocator>, usize)>,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        stack.__variant6.push_value(a)?;
        states.push_value(I::from_usize_unchecked(op.0))?;
        if let Some((b, next)) = upper {
            stack.__variant6.push_value(b)?;
            states.push_value(I::from_usize_unchecked(op.1))?;
            states.push_value(I::from_usize_unchecked(next))?;
        }
        Ok(())
    }
    #[inline(never)]
    fn __mixed_cycle_5<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        alternate: &mut bool,
        grouped: &mut bool,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let [.., base, left, op, atom] = states.as_slice() else { return Ok(()) };
        let (base, left) = (base.into_usize(), left.into_usize());
        let class = look.as_ref().unwrap().2;
        match (atom.into_usize(), class, op.into_usize()) {
            (
                24usize,
                20usize,
                30usize,
            ) if matches!(
                left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_31(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                26usize,
                20usize,
                30usize,
            ) if matches!(
                left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_30(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                27usize,
                20usize,
                30usize,
            ) if matches!(
                left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_29(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                24usize,
                22usize,
                32usize,
            ) if matches!(
                left, 29usize | 31usize | 37usize | 40usize | 43usize | 45usize | 48usize
                | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_28(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                26usize,
                22usize,
                32usize,
            ) if matches!(
                left, 29usize | 31usize | 37usize | 40usize | 43usize | 45usize | 48usize
                | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_27(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                27usize,
                22usize,
                32usize,
            ) if matches!(
                left, 29usize | 31usize | 37usize | 40usize | 43usize | 45usize | 48usize
                | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_26(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                24usize,
                23usize,
                34usize,
            ) if matches!(
                left, 29usize | 31usize | 37usize | 40usize | 43usize | 45usize | 48usize
                | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_25(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                26usize,
                23usize,
                34usize,
            ) if matches!(
                left, 29usize | 31usize | 37usize | 40usize | 43usize | 45usize | 48usize
                | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_24(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                27usize,
                23usize,
                34usize,
            ) if matches!(
                left, 29usize | 31usize | 37usize | 40usize | 43usize | 45usize | 48usize
                | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_23(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                24usize,
                21usize,
                36usize,
            ) if matches!(
                left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_22(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                26usize,
                21usize,
                36usize,
            ) if matches!(
                left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_21(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            (
                27usize,
                21usize,
                36usize,
            ) if matches!(
                left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize | 54usize
            )
                && tables.gotos[base * tables.goto_width + 5usize] as usize
                    == (left | 0x8000) => {
                return __Data::<
                    __RustyLRAllocator,
                >::__repeat_20(
                    stack,
                    ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    },
                    base,
                    class,
                );
            }
            _ => {}
        }
        if *alternate {
            match (atom.into_usize(), class, op.into_usize()) {
                (
                    24usize,
                    22usize,
                    30usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_15(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    26usize,
                    22usize,
                    30usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_14(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    27usize,
                    22usize,
                    30usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_13(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    24usize,
                    23usize,
                    30usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_12(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    26usize,
                    23usize,
                    30usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_11(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    27usize,
                    23usize,
                    30usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_10(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    24usize,
                    22usize,
                    36usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_9(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    26usize,
                    22usize,
                    36usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_8(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    27usize,
                    22usize,
                    36usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_7(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    24usize,
                    23usize,
                    36usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_6(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    26usize,
                    23usize,
                    36usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_5(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                (
                    27usize,
                    23usize,
                    36usize,
                ) if matches!(
                    left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize |
                    54usize
                )
                    && tables.gotos[base * tables.goto_width + 5usize] as usize
                        == (left | 0x8000) => {
                    let start = *consumed;
                    let result = __Data::<
                        __RustyLRAllocator,
                    >::__alternate_4(
                        stack,
                        ::rusty_lr::parser::semantic_value::BinaryRun {
                            states,
                            tables,
                            user,
                            input,
                            consumed,
                            look,
                        },
                        base,
                    );
                    *grouped = matches!(look, Some((_, _, 9usize)));
                    *alternate = !*grouped && *consumed - start >= 8;
                    return result;
                }
                _ => {}
            }
        }
        if !*alternate
            && matches!(
                left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize | 54usize
            )
            && tables.gotos[base * tables.goto_width + 5usize] as usize
                == (left | 0x8000)
        {
            match atom.into_usize() {
                26usize => {
                    let op = match op.into_usize() {
                        30usize => 20usize,
                        36usize => 21usize,
                        32usize => 22usize,
                        34usize => 23usize,
                        _ => return Ok(()),
                    };
                    states.truncate(states.len() - 2);
                    let a = stack.__variant6.pop().unwrap();
                    let args = ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    };
                    if *grouped {
                        return __Data::<
                            __RustyLRAllocator,
                        >::__operand_run_15::<true, _, _>(stack, args, a, op);
                    }
                    return __Data::<
                        __RustyLRAllocator,
                    >::__operand_run_15::<false, _, _>(stack, args, a, op);
                }
                27usize => {
                    let op = match op.into_usize() {
                        30usize => 20usize,
                        36usize => 21usize,
                        32usize => 22usize,
                        34usize => 23usize,
                        _ => return Ok(()),
                    };
                    states.truncate(states.len() - 2);
                    let a = stack.__variant6.pop().unwrap();
                    let args = ::rusty_lr::parser::semantic_value::BinaryRun {
                        states,
                        tables,
                        user,
                        input,
                        consumed,
                        look,
                    };
                    if *grouped {
                        return __Data::<
                            __RustyLRAllocator,
                        >::__operand_run_16::<true, _, _>(stack, args, a, op);
                    }
                    return __Data::<
                        __RustyLRAllocator,
                    >::__operand_run_16::<false, _, _>(stack, args, a, op);
                }
                _ => {}
            }
        }
        __Data::<
            __RustyLRAllocator,
        >::__vary(
            stack,
            ::rusty_lr::parser::semantic_value::BinaryRun {
                states,
                tables,
                user,
                input,
                consumed,
                look,
            },
            *alternate,
        )
    }
    #[inline(never)]
    fn __vary<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (AstToken, ::rusty_lr::DefaultLocation, usize)>,
    >(
        stack: &mut __Payloads<__RustyLRAllocator>,
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<
            '_,
            __Data<__RustyLRAllocator>,
            I,
            T,
        >,
        alternate: bool,
    ) -> Result<
        (),
        ::rusty_lr::parser::Failure<(usize, ::rusty_lr::DefaultReduceActionError)>,
    > {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let [.., base, left, op, atom] = states.as_slice() else { return Ok(()) };
        let (base, left) = (base.into_usize(), left.into_usize());
        let class = look.as_ref().unwrap().2;
        let is_high = |c: usize| matches!(c, 22usize | 23usize);
        let restore = |c: usize| match c {
            20usize => (30usize, 31usize),
            21usize => (36usize, 37usize),
            22usize => (32usize, 33usize),
            23usize => (34usize, 35usize),
            _ => unreachable!(),
        };
        let mut op = match op.into_usize() {
            30usize => 20usize,
            36usize => 21usize,
            32usize => 22usize,
            34usize => 23usize,
            _ => return Ok(()),
        };
        if alternate && is_high(op) && !is_high(class) {
            return Ok(());
        }
        if !matches!(
            left, 29usize | 40usize | 43usize | 45usize | 48usize | 50usize | 54usize
        ) || tables.gotos[base * tables.goto_width + 5usize] as usize != (left | 0x8000)
        {
            return Ok(());
        }
        let atom = atom.into_usize();
        let output = look;
        let mut temporary = output.take();
        let look = &mut temporary;
        let result = (|| {
            let mut state = atom;
            let mut t = stack.__terminals.pop().unwrap();
            let mut acc = stack.__variant6.pop().unwrap();
            let depth = states.len() - 2;
            states.truncate(depth);
            loop {
                let Some((term, _, class)) = look.as_ref() else { unreachable!() };
                let mut next = *class;
                if is_high(op) || !is_high(next) {
                    let a = acc;
                    let leaf_state = state;
                    acc = match leaf_state {
                        24usize => {
                            let b = __Data::<
                                __RustyLRAllocator,
                            >::__atom_14(t, term, user, &mut Default::default())
                                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                    restore(op).0,
                                    e,
                                )))?;
                            Ok::<
                                _,
                                ::rusty_lr::DefaultReduceActionError,
                            >(__Data::<__RustyLRAllocator>::__binary_dispatch(op, a, b))
                                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                    base,
                                    e,
                                )))?
                        }
                        26usize => {
                            let b = __Data::<
                                __RustyLRAllocator,
                            >::__atom_15(t, term, user, &mut Default::default())
                                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                    restore(op).0,
                                    e,
                                )))?;
                            Ok::<
                                _,
                                ::rusty_lr::DefaultReduceActionError,
                            >(__Data::<__RustyLRAllocator>::__binary_dispatch(op, a, b))
                                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                    base,
                                    e,
                                )))?
                        }
                        27usize => {
                            let b = __Data::<
                                __RustyLRAllocator,
                            >::__atom_16(t, term, user, &mut Default::default())
                                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                    restore(op).0,
                                    e,
                                )))?;
                            Ok::<
                                _,
                                ::rusty_lr::DefaultReduceActionError,
                            >(__Data::<__RustyLRAllocator>::__binary_dispatch(op, a, b))
                                .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                    base,
                                    e,
                                )))?
                        }
                        _ => unreachable!(),
                    };
                } else {
                    let mut rhs = match state {
                        24usize => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__atom_14(t, term, user, &mut Default::default())
                        }
                        26usize => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__atom_15(t, term, user, &mut Default::default())
                        }
                        27usize => {
                            __Data::<
                                __RustyLRAllocator,
                            >::__atom_16(t, term, user, &mut Default::default())
                        }
                        _ => unreachable!(),
                    }
                        .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                            restore(op).0,
                            e,
                        )))?;
                    while is_high(next) {
                        let upper = next;
                        *consumed += 1;
                        *look = None;
                        let pair = input.next();
                        let Some((_, _, c)) = pair.as_ref() else {
                            states.push_value(I::from_usize_unchecked(restore(op).0))?;
                            states.push_value(I::from_usize_unchecked(restore(op).1))?;
                            states
                                .push_value(I::from_usize_unchecked(restore(upper).0))?;
                            stack.__variant6.push_value(acc)?;
                            stack.__variant6.push_value(rhs)?;
                            return Ok(());
                        };
                        let high_state = match *c {
                            6usize => 24usize,
                            7usize => 26usize,
                            8usize => 27usize,
                            _ => {
                                states.push_value(I::from_usize_unchecked(restore(op).0))?;
                                states.push_value(I::from_usize_unchecked(restore(op).1))?;
                                states
                                    .push_value(I::from_usize_unchecked(restore(upper).0))?;
                                stack.__variant6.push_value(acc)?;
                                stack.__variant6.push_value(rhs)?;
                                *look = pair
                                    .map(|(t, l, c)| (
                                        ::rusty_lr::TerminalSymbol::Terminal(t),
                                        l,
                                        c,
                                    ));
                                return Ok(());
                            }
                        };
                        let t = pair.unwrap().0;
                        *consumed += 1;
                        *look = input
                            .next()
                            .map(|(t, l, c)| (
                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                l,
                                c,
                            ));
                        let mut resume = || -> ::rusty_lr::parser::allocation::AllocResult<
                            (),
                        > {
                            states.push_value(I::from_usize_unchecked(restore(op).0))?;
                            states.push_value(I::from_usize_unchecked(restore(op).1))?;
                            states
                                .push_value(I::from_usize_unchecked(restore(upper).0))?;
                            states.push_value(I::from_usize_unchecked(high_state))?;
                            Ok(())
                        };
                        let Some((term, _, class)) = look.as_ref() else {
                            resume()?;
                            stack.__variant6.push_value(acc)?;
                            stack.__variant6.push_value(rhs)?;
                            stack.__terminals.push_value(t)?;
                            return Ok(());
                        };
                        next = match *class {
                            20usize | 21usize | 22usize | 23usize => *class,
                            _ => {
                                resume()?;
                                stack.__variant6.push_value(acc)?;
                                stack.__variant6.push_value(rhs)?;
                                stack.__terminals.push_value(t)?;
                                return Ok(());
                            }
                        };
                        let a = rhs;
                        let leaf_state = high_state;
                        rhs = match leaf_state {
                            24usize => {
                                let b = __Data::<
                                    __RustyLRAllocator,
                                >::__atom_14(t, term, user, &mut Default::default())
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        restore(upper).0,
                                        e,
                                    )))?;
                                Ok::<
                                    _,
                                    ::rusty_lr::DefaultReduceActionError,
                                >(
                                        __Data::<__RustyLRAllocator>::__binary_dispatch(upper, a, b),
                                    )
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        restore(op).0,
                                        e,
                                    )))?
                            }
                            26usize => {
                                let b = __Data::<
                                    __RustyLRAllocator,
                                >::__atom_15(t, term, user, &mut Default::default())
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        restore(upper).0,
                                        e,
                                    )))?;
                                Ok::<
                                    _,
                                    ::rusty_lr::DefaultReduceActionError,
                                >(
                                        __Data::<__RustyLRAllocator>::__binary_dispatch(upper, a, b),
                                    )
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        restore(op).0,
                                        e,
                                    )))?
                            }
                            27usize => {
                                let b = __Data::<
                                    __RustyLRAllocator,
                                >::__atom_16(t, term, user, &mut Default::default())
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        restore(upper).0,
                                        e,
                                    )))?;
                                Ok::<
                                    _,
                                    ::rusty_lr::DefaultReduceActionError,
                                >(
                                        __Data::<__RustyLRAllocator>::__binary_dispatch(upper, a, b),
                                    )
                                    .map_err(|e| ::rusty_lr::parser::Failure::Syntax((
                                        restore(op).0,
                                        e,
                                    )))?
                            }
                            _ => unreachable!(),
                        };
                    }
                    let term = &look.as_ref().unwrap().0;
                    let (a, b) = (acc, rhs);
                    acc = Ok::<
                        _,
                        ::rusty_lr::DefaultReduceActionError,
                    >(__Data::<__RustyLRAllocator>::__binary_dispatch(op, a, b))
                        .map_err(|e| ::rusty_lr::parser::Failure::Syntax((base, e)))?;
                }
                op = next;
                *consumed += 1;
                *look = None;
                let Some((token, l, c)) = input.next() else { break };
                state = match c {
                    6usize => 24usize,
                    7usize => 26usize,
                    8usize => 27usize,
                    _ => {
                        *look = Some((
                            ::rusty_lr::TerminalSymbol::Terminal(token),
                            l,
                            c,
                        ));
                        break;
                    }
                };
                t = token;
                *consumed += 1;
                *look = input
                    .next()
                    .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
                if !matches!(look, Some((_, _, 20usize | 21usize | 22usize | 23usize))) {
                    states.push_value(I::from_usize_unchecked(restore(op).0))?;
                    states.push_value(I::from_usize_unchecked(state))?;
                    stack.__variant6.push_value(acc)?;
                    stack.__terminals.push_value(t)?;
                    return Ok(());
                }
            }
            states.push_value(I::from_usize_unchecked(restore(op).0))?;
            stack.__variant6.push_value(acc)?;
            Ok(())
        })();
        *output = temporary;
        result
    }
    #[inline(always)]
    fn __start_list_1_18(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        let mut body = __data_stack.__variant4.pop().unwrap();
        let mut ret = __data_stack.__variant8.pop().unwrap();
        let mut params = __data_stack.__variant7.pop().unwrap();
        let mut name = __data_stack.__terminals.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(name) = name else { unreachable!() };
                let ret = ret
                    .map(|t| {
                        let AstToken::Ident(s) = t else { unreachable!() };
                        s
                    });
                AstItem::Func {
                    name,
                    params,
                    ret,
                    body,
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack
            .__variant1
            .push_value({
                let __first = __res;
                ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
            })?;
        Ok(())
    }
    #[inline(always)]
    fn __append_1_19(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        let mut body = __data_stack.__variant4.pop().unwrap();
        let mut ret = __data_stack.__variant8.pop().unwrap();
        let mut params = __data_stack.__variant7.pop().unwrap();
        let mut name = __data_stack.__terminals.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(name) = name else { unreachable!() };
                let ret = ret
                    .map(|t| {
                        let AstToken::Ident(s) = t else { unreachable!() };
                        s
                    });
                AstItem::Func {
                    name,
                    params,
                    ret,
                    body,
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant1.last_mut().unwrap().push_value(__res)?;
        Ok(())
    }
    ///Item -> kw_fn ident lparen $sep(Param, comma, *) rparen (arrow, ident)? Block
    #[inline]
    fn __typed_Item_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        let mut body = __data_stack.__variant4.pop().unwrap();
        let mut ret = __data_stack.__variant8.pop().unwrap();
        let mut params = __data_stack.__variant7.pop().unwrap();
        let mut name = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(name) = name else { unreachable!() };
                let ret = ret
                    .map(|t| {
                        let AstToken::Ident(s) = t else { unreachable!() };
                        s
                    });
                AstItem::Func {
                    name,
                    params,
                    ret,
                    body,
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant2.push_value(__res)?;
        Ok(())
    }
    #[inline(always)]
    fn __start_list_2_18(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut toks = __data_stack.__variant9.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstItem::Raw(toks) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack
            .__variant1
            .push_value({
                let __first = __res;
                ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
            })?;
        Ok(())
    }
    #[inline(always)]
    fn __append_2_19(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut toks = __data_stack.__variant9.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstItem::Raw(toks) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant1.last_mut().unwrap().push_value(__res)?;
        Ok(())
    }
    ///Item -> kw_raw lbracket [^rbracket]+ rbracket semi
    #[inline]
    fn __typed_Item_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut toks = __data_stack.__variant9.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstItem::Raw(toks) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant2.push_value(__res)?;
        Ok(())
    }
    #[inline(always)]
    fn __local_list_3_21(
        __rustylr_local_term: AstToken,
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut ty = __rustylr_local_term;
        let mut name = __data_stack.__terminals.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(n) = name else { unreachable!() };
                let AstToken::Ident(t) = ty else { unreachable!() };
                (n, t)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack
            .__variant7
            .push_value({
                let __first = __res;
                ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
            })?;
        Ok(())
    }
    #[inline(always)]
    fn __start_list_3_21(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_local_term = __data_stack.__terminals.pop().unwrap();
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut ty = __rustylr_local_term;
        let mut name = __data_stack.__terminals.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(n) = name else { unreachable!() };
                let AstToken::Ident(t) = ty else { unreachable!() };
                (n, t)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack
            .__variant7
            .push_value({
                let __first = __res;
                ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
            })?;
        Ok(())
    }
    #[inline(always)]
    fn __local_list_3_22(
        __rustylr_local_term: AstToken,
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut ty = __rustylr_local_term;
        let mut name = __data_stack.__terminals.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(n) = name else { unreachable!() };
                let AstToken::Ident(t) = ty else { unreachable!() };
                (n, t)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant7.last_mut().unwrap().push_value(__res)?;
        Ok(())
    }
    #[inline(always)]
    fn __typed_Param_0(
        data_stack: &mut __Payloads<__RustyLRAllocator>,
        loc: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        push: bool,
        t: &::rusty_lr::TerminalSymbol<AstToken>,
        u: &mut (),
        l: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let term = data_stack.__terminals.pop().unwrap();
        Self::__from_terminal_3(term, data_stack, loc, push, t, u, l)
    }
    ///Param -> ident colon ident
    #[inline(always)]
    fn __from_terminal_3(
        __rustylr_local_term: AstToken,
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut ty = __rustylr_local_term;
        let mut name = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(n) = name else { unreachable!() };
                let AstToken::Ident(t) = ty else { unreachable!() };
                (n, t)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant3.push_value(__res)?;
        Ok(())
    }
    #[inline(always)]
    fn __start_list_5_55(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        let mut value = __data_stack.__variant6.pop().unwrap();
        let mut ty = __data_stack.__variant8.pop().unwrap();
        let mut name = __data_stack.__terminals.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(name) = name else { unreachable!() };
                let ty = ty
                    .map(|t| {
                        let AstToken::Ident(s) = t else { unreachable!() };
                        s
                    });
                AstStmt::Let { name, ty, value }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack
            .__variant4
            .push_value({
                let __first = __res;
                ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
            })?;
        Ok(())
    }
    #[inline(always)]
    fn __append_5_56(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        let mut value = __data_stack.__variant6.pop().unwrap();
        let mut ty = __data_stack.__variant8.pop().unwrap();
        let mut name = __data_stack.__terminals.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(name) = name else { unreachable!() };
                let ty = ty
                    .map(|t| {
                        let AstToken::Ident(s) = t else { unreachable!() };
                        s
                    });
                AstStmt::Let { name, ty, value }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant4.last_mut().unwrap().push_value(__res)?;
        Ok(())
    }
    ///Stmt -> kw_let ident (colon, ident)? eq Expr semi
    #[inline]
    fn __typed_Stmt_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        let mut value = __data_stack.__variant6.pop().unwrap();
        let mut ty = __data_stack.__variant8.pop().unwrap();
        let mut name = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(name) = name else { unreachable!() };
                let ty = ty
                    .map(|t| {
                        let AstToken::Ident(s) = t else { unreachable!() };
                        s
                    });
                AstStmt::Let { name, ty, value }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant5.push_value(__res)?;
        Ok(())
    }
    #[inline(always)]
    fn __start_list_6_55(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut value = __data_stack.__variant10.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstStmt::Return(value) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack
            .__variant4
            .push_value({
                let __first = __res;
                ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
            })?;
        Ok(())
    }
    #[inline(always)]
    fn __append_6_56(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut value = __data_stack.__variant10.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstStmt::Return(value) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant4.last_mut().unwrap().push_value(__res)?;
        Ok(())
    }
    ///Stmt -> kw_return Expr? semi
    #[inline]
    fn __typed_Stmt_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut value = __data_stack.__variant10.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstStmt::Return(value) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant5.push_value(__res)?;
        Ok(())
    }
    #[inline(always)]
    fn __start_list_7_55(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut else_blk = __data_stack.__variant11.pop().unwrap();
        let mut then_blk = __data_stack.__variant4.pop().unwrap();
        let mut cond = __data_stack.__variant6.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                AstStmt::If {
                    cond,
                    then_blk,
                    else_blk,
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack
            .__variant4
            .push_value({
                let __first = __res;
                ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
            })?;
        Ok(())
    }
    #[inline(always)]
    fn __append_7_56(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut else_blk = __data_stack.__variant11.pop().unwrap();
        let mut then_blk = __data_stack.__variant4.pop().unwrap();
        let mut cond = __data_stack.__variant6.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                AstStmt::If {
                    cond,
                    then_blk,
                    else_blk,
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant4.last_mut().unwrap().push_value(__res)?;
        Ok(())
    }
    ///Stmt -> kw_if Expr Block (kw_else, Block)?
    #[inline]
    fn __typed_Stmt_2(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut else_blk = __data_stack.__variant11.pop().unwrap();
        let mut then_blk = __data_stack.__variant4.pop().unwrap();
        let mut cond = __data_stack.__variant6.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                AstStmt::If {
                    cond,
                    then_blk,
                    else_blk,
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant5.push_value(__res)?;
        Ok(())
    }
    #[inline(always)]
    fn __start_list_8_55(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut e = __data_stack.__variant6.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstStmt::Expr(e) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack
            .__variant4
            .push_value({
                let __first = __res;
                ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
            })?;
        Ok(())
    }
    #[inline(always)]
    fn __append_8_56(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        let __push_data = true;
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut e = __data_stack.__variant6.pop().unwrap();
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstStmt::Expr(e) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant4.last_mut().unwrap().push_value(__res)?;
        Ok(())
    }
    ///Stmt -> Expr semi
    #[inline]
    fn __typed_Stmt_3(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut e = __data_stack.__variant6.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstStmt::Expr(e) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant5.push_value(__res)?;
        Ok(())
    }
    ///Expr -> Expr plus Expr
    #[inline]
    fn __typed_Expr_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = __data_stack.__variant6.pop().unwrap();
        let mut a = __data_stack.__variant6.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstExpr::BinOp(b'+', Box::new(a), Box::new(b)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant6.push_value(__res)?;
        Ok(())
    }
    ///Expr -> Expr minus Expr
    #[inline]
    fn __typed_Expr_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = __data_stack.__variant6.pop().unwrap();
        let mut a = __data_stack.__variant6.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstExpr::BinOp(b'-', Box::new(a), Box::new(b)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant6.push_value(__res)?;
        Ok(())
    }
    ///Expr -> Expr star Expr
    #[inline]
    fn __typed_Expr_2(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = __data_stack.__variant6.pop().unwrap();
        let mut a = __data_stack.__variant6.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstExpr::BinOp(b'*', Box::new(a), Box::new(b)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant6.push_value(__res)?;
        Ok(())
    }
    ///Expr -> Expr slash Expr
    #[inline]
    fn __typed_Expr_3(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = __data_stack.__variant6.pop().unwrap();
        let mut a = __data_stack.__variant6.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ AstExpr::BinOp(b'/', Box::new(a), Box::new(b)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant6.push_value(__res)?;
        Ok(())
    }
    ///Expr -> ident lparen $sep(Expr, comma, *) rparen
    #[inline(always)]
    fn __typed_Expr_4(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut args = __data_stack.__variant12.pop().unwrap();
        let mut callee = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(callee) = callee else { unreachable!() };
                AstExpr::Call { callee, args }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant6.push_value(__res)?;
        Ok(())
    }
    ///Expr -> ident
    #[inline(always)]
    fn __typed_Expr_5(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut name = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Ident(name) = name else { unreachable!() };
                AstExpr::Ident(name)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant6.push_value(__res)?;
        Ok(())
    }
    ///Expr -> str_lit
    #[inline(always)]
    fn __typed_Expr_6(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut s = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::StrLit(s) = s else { unreachable!() };
                AstExpr::StrLit(s)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant6.push_value(__res)?;
        Ok(())
    }
    ///Expr -> int_lit
    #[inline(always)]
    fn __typed_Expr_7(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut n = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let AstToken::Int(n) = n else { unreachable!() };
                AstExpr::Int(n)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.__variant6.push_value(__res)?;
        Ok(())
    }
    ///Item+ -> Item
    #[inline]
    fn __typed__ItemPlusInner6_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = __data_stack.__variant2.pop().unwrap();
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        __data_stack.__variant1.push_value(__res)?;
        Ok(())
    }
    ///Item+ -> Item+ Item
    #[inline]
    fn __typed__ItemPlusInner6_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = __data_stack.__variant2.pop().unwrap();
        debug_assert!(__push_data);
        let __rustylr_items = __data_stack.__variant1.last_mut().unwrap();
        __rustylr_items.push_value(A)?;
        Ok(())
    }
    ///$sep(Param, comma, +) -> Param
    #[inline]
    fn __typed__ParamSepPlusInner8_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = __data_stack.__variant3.pop().unwrap();
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        __data_stack.__variant7.push_value(__res)?;
        Ok(())
    }
    ///$sep(Param, comma, +) -> $sep(Param, comma, +) comma Param
    #[inline]
    fn __typed__ParamSepPlusInner8_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = __data_stack.__variant3.pop().unwrap();
        debug_assert!(__push_data);
        let __rustylr_items = __data_stack.__variant7.last_mut().unwrap();
        __rustylr_items.push_value(__token1)?;
        Ok(())
    }
    ///$sep(Param, comma, *) ->
    #[inline]
    fn __typed__ParamSepStar9_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        debug_assert!(__push_data);
        let __res = ::rusty_lr::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.__variant7.push_value(__res)?;
        Ok(())
    }
    ///(arrow, ident)? -> (arrow, ident)
    #[inline]
    fn __typed___Group10Question11_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __res = Some(A);
        __data_stack.__variant8.push_value(__res)?;
        Ok(())
    }
    ///(arrow, ident)? ->
    #[inline]
    fn __typed___Group10Question11_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.__variant8.push_value(__res)?;
        Ok(())
    }
    ///[^rbracket]+ -> [^rbracket]
    #[inline]
    fn __typed___TermSet12PlusInner13_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        __data_stack.__variant9.push_value(__res)?;
        Ok(())
    }
    ///[^rbracket]+ -> [^rbracket]+ [^rbracket]
    #[inline]
    fn __typed___TermSet12PlusInner13_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __rustylr_items = __data_stack.__variant9.last_mut().unwrap();
        __rustylr_items.push_value(A)?;
        Ok(())
    }
    ///Stmt+ -> Stmt
    #[inline]
    fn __typed__StmtPlusInner15_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = __data_stack.__variant5.pop().unwrap();
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        __data_stack.__variant4.push_value(__res)?;
        Ok(())
    }
    ///Stmt+ -> Stmt+ Stmt
    #[inline]
    fn __typed__StmtPlusInner15_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = __data_stack.__variant5.pop().unwrap();
        debug_assert!(__push_data);
        let __rustylr_items = __data_stack.__variant4.last_mut().unwrap();
        __rustylr_items.push_value(A)?;
        Ok(())
    }
    ///Stmt* ->
    #[inline]
    fn __typed__StmtStar16_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        debug_assert!(__push_data);
        let __res = ::rusty_lr::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.__variant4.push_value(__res)?;
        Ok(())
    }
    ///(colon, ident)? -> (colon, ident)
    #[inline]
    fn __typed___Group17Question18_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = __data_stack.__terminals.pop().unwrap();
        debug_assert!(__push_data);
        let __res = Some(A);
        __data_stack.__variant8.push_value(__res)?;
        Ok(())
    }
    ///(colon, ident)? ->
    #[inline]
    fn __typed___Group17Question18_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.__variant8.push_value(__res)?;
        Ok(())
    }
    ///Expr? -> Expr
    #[inline]
    fn __typed__ExprQuestion19_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = __data_stack.__variant6.pop().unwrap();
        debug_assert!(__push_data);
        let __res = Some(A);
        __data_stack.__variant10.push_value(__res)?;
        Ok(())
    }
    ///Expr? ->
    #[inline]
    fn __typed__ExprQuestion19_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.__variant10.push_value(__res)?;
        Ok(())
    }
    ///(kw_else, Block)? -> (kw_else, Block)
    #[inline]
    fn __typed___Group20Question21_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = __data_stack.__variant4.pop().unwrap();
        debug_assert!(__push_data);
        let __res = Some(A);
        __data_stack.__variant11.push_value(__res)?;
        Ok(())
    }
    ///(kw_else, Block)? ->
    #[inline]
    fn __typed___Group20Question21_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.__variant11.push_value(__res)?;
        Ok(())
    }
    ///$sep(Expr, comma, +) -> Expr
    #[inline]
    fn __typed__ExprSepPlusInner22_0(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = __data_stack.__variant6.pop().unwrap();
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        __data_stack.__variant12.push_value(__res)?;
        Ok(())
    }
    ///$sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
    #[inline]
    fn __typed__ExprSepPlusInner22_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = __data_stack.__variant6.pop().unwrap();
        debug_assert!(__push_data);
        let __rustylr_items = __data_stack.__variant12.last_mut().unwrap();
        __rustylr_items.push_value(__token1)?;
        Ok(())
    }
    ///$sep(Expr, comma, *) ->
    #[inline]
    fn __typed__ExprSepStar23_1(
        __data_stack: &mut __Payloads<__RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = __data_stack.allocator;
        debug_assert!(__push_data);
        let __res = ::rusty_lr::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.__variant12.push_value(__res)?;
        Ok(())
    }
    #[inline(always)]
    fn __dispatch(
        data_stack: &mut __Payloads<__RustyLRAllocator>,
        location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        push_data: bool,
        rule_index: usize,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        user_data: &mut (),
        location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        match rule_index {
            1usize => {
                Self::__typed_Item_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::__typed_Item_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::__typed_Param_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 3usize);
                }
                debug_assert!(push_data);
                Ok(())
            }
            5usize => {
                Self::__typed_Stmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::__typed_Stmt_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::__typed_Stmt_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            8usize => {
                Self::__typed_Stmt_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            9usize => {
                Self::__typed_Expr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            10usize => {
                Self::__typed_Expr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::__typed_Expr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize => {
                Self::__typed_Expr_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::__typed_Expr_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::__typed_Expr_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            15usize => {
                Self::__typed_Expr_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            16usize => {
                Self::__typed_Expr_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            17usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 3usize);
                }
                debug_assert!(push_data);
                Ok(())
            }
            18usize => {
                Self::__typed__ItemPlusInner6_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            19usize => {
                Self::__typed__ItemPlusInner6_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            20usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 1usize);
                }
                debug_assert!(push_data);
                Ok(())
            }
            21usize => {
                Self::__typed__ParamSepPlusInner8_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            22usize => {
                Self::__typed__ParamSepPlusInner8_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            23usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 1usize);
                }
                debug_assert!(push_data);
                Ok(())
            }
            24usize => {
                Self::__typed__ParamSepStar9_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            25usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                debug_assert!(push_data);
                Ok(())
            }
            26usize => {
                Self::__typed___Group10Question11_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            27usize => {
                Self::__typed___Group10Question11_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            52usize => {
                Self::__typed___TermSet12PlusInner13_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            53usize => {
                Self::__typed___TermSet12PlusInner13_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            54usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 1usize);
                }
                debug_assert!(push_data);
                Ok(())
            }
            55usize => {
                Self::__typed__StmtPlusInner15_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::__typed__StmtPlusInner15_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            57usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 1usize);
                }
                debug_assert!(push_data);
                Ok(())
            }
            58usize => {
                Self::__typed__StmtStar16_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            59usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                debug_assert!(push_data);
                Ok(())
            }
            60usize => {
                Self::__typed___Group17Question18_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            61usize => {
                Self::__typed___Group17Question18_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            62usize => {
                Self::__typed__ExprQuestion19_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            63usize => {
                Self::__typed__ExprQuestion19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            64usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                debug_assert!(push_data);
                Ok(())
            }
            65usize => {
                Self::__typed___Group20Question21_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            66usize => {
                Self::__typed___Group20Question21_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            67usize => {
                Self::__typed__ExprSepPlusInner22_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            68usize => {
                Self::__typed__ExprSepPlusInner22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            69usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 1usize);
                }
                debug_assert!(push_data);
                Ok(())
            }
            70usize => {
                Self::__typed__ExprSepStar23_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            _ => unreachable!(),
        }
    }
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr::parser::table::PackedActions<u8, 28usize, 25usize>,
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
            0, 1, 1, 2, 3, 4, 4, 4, 4, 5, 5, 5, 5, 5, 5, 5, 5, 5, 6, 6, 7, 8, 8, 9, 9,
            10, 11, 11, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
            12, 12, 12, 12, 12, 12, 12, 12, 13, 13, 14, 15, 15, 16, 16, 17, 18, 18, 19,
            19, 20, 21, 21, 22, 22, 23, 23, 24,
        ],
        rule_lengths: &[
            1, 7, 5, 3, 3, 6, 3, 4, 2, 3, 3, 3, 3, 4, 1, 1, 1, 3, 1, 2, 1, 1, 3, 1, 0, 2,
            1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 2, 1, 1, 2, 1, 0, 2, 1, 0, 1, 0, 2, 1, 0, 1, 3, 1, 0, 3,
        ],
        shift_term_data: &[
            2147516443, 65536, 2162693, 2147614726, 262159, 2147614726, 360458, 393234,
            2147909638, 524299, 557057, 1540098, 1605636, 2148270086, 2148335623,
            2148368392, 917513, 2148073478, 622609, 2148139014, 753683, 2148270086,
            2148335623, 2148368392, 917513, 819209, 2148270086, 2148335623, 2148368392,
            917513, 2148270086, 2148335623, 2148368392, 917513, 983060, 1179669, 1048598,
            1114135, 2148270086, 2148335623, 2148368392, 917513, 1048598, 1114135,
            2148270086, 2148335623, 2148368392, 917513, 2148270086, 2148335623,
            2148368392, 917513, 2148270086, 2148335623, 2148368392, 917513, 1048598,
            1114135, 1277967, 2148270086, 2148335623, 2148368392, 917513, 983060,
            1179669, 1048598, 1114135, 1376266, 1441802, 983060, 1179669, 1048598,
            1114135, 1507344, 983060, 1179669, 1048598, 1114135, 2148270086, 2148335623,
            2148368392, 917513, 524299, 983060, 1179669, 1048598, 1114135, 2148270086,
            2148335623, 2148368392, 917513, 983060, 1179669, 1048598, 1114135, 1703952,
            1802256, 983060, 1179669, 1048598, 1114135, 557057, 1540098, 1605636,
            2148270086, 2148335623, 2148368392, 917513, 1933324, 1998851, 524299,
            2195469, 2149711872, 2149711873, 2149711874, 2149711875, 2149711876,
            2149711877, 2149711878, 2149711879, 2149711880, 2149711881, 2149711882,
            2149711883, 2149711884, 2149711885, 2149711887, 2149711888, 2149711889,
            2149711890, 2149711891, 2149711892, 2149711893, 2149711894, 2149711895,
            2149711896, 2149777408, 2149777409, 2149777410, 2149777411, 2149777412,
            2149777413, 2149777414, 2149777415, 2149777416, 2149777417, 2149777418,
            2149777419, 2149777420, 2149777421, 2149777423, 2149777424, 2149777425,
            2149777426, 2149777427, 2149777428, 2149777429, 2149777430, 2149777431,
            2149777432, 2149908506, 65536, 2162693,
        ],
        shift_term_offsets: &[
            0, 1, 3, 3, 4, 4, 4, 4, 5, 6, 6, 7, 8, 9, 9, 9, 10, 17, 18, 19, 20, 20, 20,
            21, 25, 26, 30, 30, 30, 34, 38, 42, 44, 48, 48, 52, 52, 56, 58, 59, 63, 67,
            68, 68, 73, 73, 78, 78, 82, 87, 91, 95, 96, 96, 96, 101, 101, 108, 108, 109,
            109, 110, 111, 111, 111, 111, 111, 112, 136, 136, 160, 160, 160, 160, 161,
            161, 161, 163, 163,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2149875712, 2149941249, 2149974022, 2149875719, 2147680258, 2147713032,
            2147811337, 2147778562, 2147942410, 2147975179, 2149613571, 2149220356,
            2149253125, 2149318671, 2149384208, 2148171793, 2148204562, 2148958213,
            2148433925, 2148728854, 2148827159, 2148892677, 2148499461, 2148564997,
            2148630533, 2148696069, 2148794373, 2149056517, 2149449731, 2149122053,
            2149154835, 2149351428, 2149253125, 2149548052, 2149580821, 2149515267,
            2149711884, 2149744653, 2149810190, 2149777420, 2150006785,
        ],
        shift_nonterm_offsets: &[
            0, 0, 4, 4, 7, 7, 7, 7, 7, 8, 8, 8, 10, 10, 10, 10, 11, 15, 15, 17, 17, 17,
            17, 17, 18, 18, 21, 21, 21, 22, 22, 23, 23, 24, 24, 25, 25, 26, 26, 26, 27,
            27, 27, 27, 27, 27, 27, 27, 28, 29, 31, 31, 31, 31, 31, 31, 31, 33, 33, 33,
            33, 35, 36, 36, 36, 36, 36, 36, 39, 39, 40, 40, 40, 40, 40, 40, 40, 41, 41,
        ],
        reduce_data: &[
            10, 1, 24, 10, 1, 3, 15, 1, 3, 10, 1, 21, 15, 1, 21, 10, 1, 23, 10, 1, 22,
            15, 1, 22, 11, 1, 27, 11, 1, 25, 11, 1, 26, 12, 1, 58, 19, 1, 61, 19, 1, 59,
            19, 1, 60, 10, 1, 14, 11, 1, 14, 15, 1, 14, 16, 1, 14, 20, 1, 14, 21, 1, 14,
            22, 1, 14, 23, 1, 14, 10, 1, 70, 10, 1, 15, 11, 1, 15, 15, 1, 15, 16, 1, 15,
            20, 1, 15, 21, 1, 15, 22, 1, 15, 23, 1, 15, 10, 1, 16, 11, 1, 16, 15, 1, 16,
            16, 1, 16, 20, 1, 16, 21, 1, 16, 22, 1, 16, 23, 1, 16, 10, 1, 67, 15, 1, 67,
            10, 1, 9, 11, 1, 9, 15, 1, 9, 16, 1, 9, 20, 1, 9, 21, 1, 9, 10, 1, 11, 11, 1,
            11, 15, 1, 11, 16, 1, 11, 20, 1, 11, 21, 1, 11, 22, 1, 11, 23, 1, 11, 10, 1,
            12, 11, 1, 12, 15, 1, 12, 16, 1, 12, 20, 1, 12, 21, 1, 12, 22, 1, 12, 23, 1,
            12, 10, 1, 10, 11, 1, 10, 15, 1, 10, 16, 1, 10, 20, 1, 10, 21, 1, 10, 10, 1,
            69, 10, 1, 68, 15, 1, 68, 10, 1, 13, 11, 1, 13, 15, 1, 13, 16, 1, 13, 20, 1,
            13, 21, 1, 13, 22, 1, 13, 23, 1, 13, 10, 1, 17, 11, 1, 17, 15, 1, 17, 16, 1,
            17, 20, 1, 17, 21, 1, 17, 22, 1, 17, 23, 1, 17, 1, 1, 5, 2, 1, 5, 4, 1, 5, 6,
            1, 5, 7, 1, 5, 8, 1, 5, 9, 1, 5, 12, 1, 5, 16, 1, 63, 16, 1, 62, 1, 1, 6, 2,
            1, 6, 4, 1, 6, 6, 1, 6, 7, 1, 6, 8, 1, 6, 9, 1, 6, 12, 1, 6, 1, 1, 55, 2, 1,
            55, 4, 1, 55, 6, 1, 55, 7, 1, 55, 8, 1, 55, 9, 1, 55, 12, 1, 55, 1, 1, 8, 2,
            1, 8, 4, 1, 8, 6, 1, 8, 7, 1, 8, 8, 1, 8, 9, 1, 8, 12, 1, 8, 12, 1, 57, 1, 1,
            56, 2, 1, 56, 4, 1, 56, 6, 1, 56, 7, 1, 56, 8, 1, 56, 9, 1, 56, 12, 1, 56, 0,
            1, 4, 1, 1, 4, 2, 1, 4, 3, 1, 4, 4, 1, 4, 5, 1, 4, 6, 1, 4, 7, 1, 4, 8, 1, 4,
            9, 1, 4, 12, 1, 4, 26, 1, 4, 1, 1, 66, 2, 1, 66, 4, 1, 66, 6, 1, 66, 7, 1,
            66, 8, 1, 66, 9, 1, 66, 12, 1, 66, 1, 1, 64, 2, 1, 64, 4, 1, 64, 6, 1, 64, 7,
            1, 64, 8, 1, 64, 9, 1, 64, 12, 1, 64, 1, 1, 65, 2, 1, 65, 4, 1, 65, 6, 1, 65,
            7, 1, 65, 8, 1, 65, 9, 1, 65, 12, 1, 65, 1, 1, 7, 2, 1, 7, 4, 1, 7, 6, 1, 7,
            7, 1, 7, 8, 1, 7, 9, 1, 7, 12, 1, 7, 0, 1, 1, 5, 1, 1, 26, 1, 1, 0, 1, 52, 1,
            1, 52, 2, 1, 52, 3, 1, 52, 4, 1, 52, 5, 1, 52, 6, 1, 52, 7, 1, 52, 8, 1, 52,
            9, 1, 52, 10, 1, 52, 11, 1, 52, 12, 1, 52, 13, 1, 52, 14, 1, 52, 15, 1, 52,
            16, 1, 52, 17, 1, 52, 18, 1, 52, 19, 1, 52, 20, 1, 52, 21, 1, 52, 22, 1, 52,
            23, 1, 52, 24, 1, 52, 14, 1, 54, 0, 1, 53, 1, 1, 53, 2, 1, 53, 3, 1, 53, 4,
            1, 53, 5, 1, 53, 6, 1, 53, 7, 1, 53, 8, 1, 53, 9, 1, 53, 10, 1, 53, 11, 1,
            53, 12, 1, 53, 13, 1, 53, 14, 1, 53, 15, 1, 53, 16, 1, 53, 17, 1, 53, 18, 1,
            53, 19, 1, 53, 20, 1, 53, 21, 1, 53, 22, 1, 53, 23, 1, 53, 24, 1, 53, 0, 1,
            2, 5, 1, 2, 26, 1, 2, 0, 1, 18, 5, 1, 18, 26, 1, 18, 26, 1, 20, 0, 1, 19, 5,
            1, 19, 26, 1, 19,
        ],
        reduce_offsets: &[
            0, 0, 0, 0, 3, 3, 9, 15, 18, 18, 24, 24, 27, 27, 30, 33, 33, 36, 36, 39, 39,
            42, 45, 45, 45, 69, 72, 96, 120, 120, 126, 126, 144, 144, 168, 168, 192, 192,
            210, 213, 213, 219, 219, 243, 243, 267, 267, 291, 291, 291, 294, 297, 297,
            321, 345, 345, 369, 372, 396, 396, 432, 456, 456, 480, 504, 528, 537, 537,
            537, 612, 615, 690, 690, 699, 699, 699, 708, 711, 720,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = AstToken;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u8;
    type ReduceRules = u8;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CONFLICTS: bool = false;
    const HAS_CHAINS: bool = true;
    const HAS_TERMINAL_FOLDS: bool = false;
    #[inline(always)]
    fn default_reduction(state: usize, class: Self::TermClass) -> Option<usize> {
        static MASKS: [u64; 78usize] = [
            0u64, 0u64, 0u64, 0u64, 0u64, 33792u64, 33792u64, 0u64, 0u64, 33792u64, 0u64,
            0u64, 0u64, 2048u64, 2048u64, 0u64, 0u64, 0u64, 0u64, 0u64, 524288u64,
            524288u64, 0u64, 0u64, 0u64, 0u64, 15830016u64, 15830016u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 15830016u64, 0u64, 15830016u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 15830016u64, 0u64, 15830016u64, 0u64, 5078u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 5078u64, 5078u64, 0u64, 5078u64, 0u64, 5078u64, 0u64,
            67113983u64, 0u64, 0u64, 5078u64, 5078u64, 5078u64, 67108897u64, 0u64, 0u64,
            33554431u64, 0u64, 33554431u64, 0u64, 67108897u64, 0u64, 0u64, 67108897u64,
            0u64, 67108897u64,
        ];
        static RULES: [u16; 78usize] = [
            0u16, 0u16, 0u16, 0u16, 0u16, 4u16, 22u16, 0u16, 0u16, 23u16, 0u16, 0u16,
            0u16, 26u16, 27u16, 0u16, 0u16, 0u16, 0u16, 0u16, 60u16, 61u16, 0u16, 0u16,
            0u16, 0u16, 16u16, 17u16, 0u16, 0u16, 0u16, 0u16, 0u16, 12u16, 0u16, 13u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 14u16, 0u16, 18u16, 0u16, 6u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 7u16, 56u16, 0u16, 9u16, 0u16, 57u16, 0u16, 5u16,
            0u16, 0u16, 65u16, 66u16, 8u16, 2u16, 0u16, 0u16, 53u16, 0u16, 54u16, 0u16,
            3u16, 0u16, 0u16, 19u16, 0u16, 20u16,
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
    const BATCH_ACTIONS: &'static [u32] = {
        static CELLS: [u32; 2184usize] = {
            let direct = <Parser as ::rusty_lr::parser::Parser>::DIRECT.unwrap();
            let offsets = [
                1u16, 0u16, 0u16, 0u16, 1u16, 0u16, 3u16, 4u16, 3u16, 4u16, 0u16, 1u16,
                0u16, 1u16, 3u16, 2u16, 3u16, 2u16, 3u16, 1u16, 0u16, 2u16, 1u16, 2u16,
                0u16,
            ];
            let mut cells = [0; 2184usize];
            let mut i = 0;
            while i < 2184usize {
                let raw = direct.actions[i];
                cells[i] = if raw >> 31 != 0 {
                    (raw & !(0x3ff << 12))
                        | (offsets[(raw >> 12 & 0x3ff) as usize] as u32) << 12
                } else {
                    raw
                };
                i += 1;
            }
            cells
        };
        &CELLS
    };
    #[allow(long_running_const_eval)]
    const CONTINUATIONS: &'static [u64] = {
        static NEXT: [u64; 2156usize] = {
            let direct = <Parser as ::rusty_lr::parser::Parser>::DIRECT.unwrap();
            let sources = [
                0usize, 26usize, 25usize, 77usize, 31usize, 32usize, 83usize, 84usize,
                202usize, 0usize, 0usize, 285usize, 286usize, 0usize, 0usize, 378usize,
                405usize, 404usize, 415usize, 416usize, 467usize, 468usize, 0usize,
                580usize, 0usize, 630usize, 647usize, 648usize, 705usize, 0usize,
                755usize, 0usize, 805usize, 0usize, 855usize, 0usize, 905usize, 0usize,
                0usize, 980usize, 0usize, 0usize, 0usize, 0usize, 0usize, 0usize, 0usize,
                1180usize, 1203usize, 1230usize, 1244usize, 0usize, 0usize, 0usize,
                0usize, 0usize, 1405usize, 1404usize, 0usize, 0usize, 1520usize,
                1528usize, 1521usize, 0usize, 0usize, 0usize, 0usize, 1687usize,
                1688usize, 1737usize, 1689usize, 0usize, 0usize, 0usize, 0usize, 0usize,
                1901usize,
            ];
            let mut rows = [0; 2156usize];
            let mut i = 0;
            while i < 2156usize {
                let target = direct.gotos[sources[i / 28usize]];
                let action = <Parser as ::rusty_lr::parser::Parser>::BATCH_ACTIONS[(target
                    as usize & 0x7fff) * 28usize + i % 28usize];
                rows[i] = (action as u64) << 16 | target as u64;
                i += 1;
            }
            rows
        };
        &NEXT
    };
    const DIRECT: Option<::rusty_lr::parser::table::DirectTables> = {
        static ACTIONS: [u32; 2184usize] = Parser::__ROWS.actions::<2184usize>(28usize);
        static GOTOS: [u16; 1950usize] = Parser::__ROWS.gotos::<1950usize>(25usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 28usize,
            goto_width: 25usize,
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
            }; 72usize];
            let mut i = 0;
            while i < 72usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 78usize];
            states[74usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[2, 3, 2, 4, 5, 2, 71, 72, 2];
            const STEPS: &[u16] = &[32774, 9, 17, 32774, 14, 16];
            let mut steps = [ChainStep {
                expected: TerminalClasses::from_usize(0),
                target: ShiftTarget::new(0, false),
                next_offset: 0,
            }; 6usize];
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
                        let mut ids = [0; 72usize];
                        let mut i = 0;
                        while i < 72usize {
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
        