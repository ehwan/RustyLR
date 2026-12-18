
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
///Alias of [`ModuleDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type ModuleContext = ModuleDfsContext;
#[allow(non_camel_case_types, dead_code)]
pub type ModuleDfsContext = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    Data,
    ModuleExtracter,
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
pub type Tables = ::rusty_lr::parser::table::DenseFlatTables<
    TerminalClasses,
    NonTerminals,
    u8,
    u8,
>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr::parser::nondeterministic::ParseError<
    AstToken,
    ::rusty_lr::DefaultLocation,
    ::rusty_lr::DefaultReduceActionError,
    (),
>;
/// A enum that represents terminal classes
#[allow(non_camel_case_types, dead_code)]
#[derive(
    Clone,
    Copy,
    std::hash::Hash,
    std::cmp::PartialEq,
    std::cmp::Eq,
    std::cmp::PartialOrd,
    std::cmp::Ord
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
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 28usize, "Terminal class index {} is out of bounds (max {})", value,
            28usize
        );
        unsafe { ::std::mem::transmute(value as usize) }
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
            TerminalClasses::__rustylr_other_terminals => "__rustylr_other_terminals",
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
impl std::fmt::Display for TerminalClasses {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for TerminalClasses {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
/// An enum that represents non-terminal symbols
#[allow(non_camel_case_types, dead_code)]
#[derive(
    Clone,
    Copy,
    std::hash::Hash,
    std::cmp::PartialEq,
    std::cmp::Eq,
    std::cmp::PartialOrd,
    std::cmp::Ord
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
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 25usize, "Non-terminal index {} is out of bounds (max {})", value,
            25usize
        );
        unsafe { ::std::mem::transmute(value as usize) }
    }
}
impl std::fmt::Display for NonTerminals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for NonTerminals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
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
pub type Data = __RustyLRData<
    AstToken,
    Vec<AstItem>,
    AstItem,
    (String, String),
    Vec<AstStmt>,
    AstStmt,
    AstExpr,
    Vec<(String, String)>,
    Option<AstToken>,
    Vec<AstToken>,
    Option<AstExpr>,
    Option<Vec<AstStmt>>,
    Vec<AstExpr>,
>;
impl ::std::fmt::Debug for Data {
    fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
        match self {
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
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data> for ModuleExtracter {
    type StartType = Vec<AstItem>;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: Data) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            Data::__variant1(val) => Some(val),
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
impl Data {
    ///Item -> kw_fn ident lparen $sep(Param, comma, *) rparen (arrow, ident)? Block
    #[inline]
    fn reduce_Item_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        let mut body = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut ret = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut params = match __data_stack.pop().unwrap() {
            Data::__variant7(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Item -> kw_raw lbracket [^rbracket]+ rbracket semi
    #[inline]
    fn reduce_Item_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut toks = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { AstItem::Raw(toks) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Param -> ident colon ident
    #[inline]
    fn reduce_Param_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut ty = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let AstToken::Ident(n) = name else { unreachable!() };
            let AstToken::Ident(t) = ty else { unreachable!() };
            (n, t)
        };
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Block -> lbrace Stmt* rbrace
    #[inline]
    fn reduce_Block_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut stmts = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = stmts;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_let ident (colon, ident)? eq Expr semi
    #[inline]
    fn reduce_Stmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        __data_stack.pop();
        let mut value = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut ty = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let AstToken::Ident(name) = name else { unreachable!() };
            let ty = ty
                .map(|t| {
                    let AstToken::Ident(s) = t else { unreachable!() };
                    s
                });
            AstStmt::Let { name, ty, value }
        };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_return Expr? semi
    #[inline]
    fn reduce_Stmt_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant10(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut value = match __data_stack.pop().unwrap() {
            Data::__variant10(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { AstStmt::Return(value) };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_if Expr Block (kw_else, Block)?
    #[inline]
    fn reduce_Stmt_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant11(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut else_blk = match __data_stack.pop().unwrap() {
            Data::__variant11(val) => val,
            _ => unreachable!(),
        };
        let mut then_blk = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            AstStmt::If {
                cond,
                then_blk,
                else_blk,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> Expr semi
    #[inline]
    fn reduce_Stmt_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { AstStmt::Expr(e) };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr plus Expr
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { AstExpr::BinOp(b'+', Box::new(a), Box::new(b)) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr minus Expr
    #[inline]
    fn reduce_Expr_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { AstExpr::BinOp(b'-', Box::new(a), Box::new(b)) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr star Expr
    #[inline]
    fn reduce_Expr_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { AstExpr::BinOp(b'*', Box::new(a), Box::new(b)) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr slash Expr
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { AstExpr::BinOp(b'/', Box::new(a), Box::new(b)) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> ident lparen $sep(Expr, comma, *) rparen
    #[inline]
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant12(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut args = match __data_stack.pop().unwrap() {
            Data::__variant12(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut callee = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let AstToken::Ident(callee) = callee else { unreachable!() };
            AstExpr::Call { callee, args }
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> ident
    #[inline]
    fn reduce_Expr_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let AstToken::Ident(name) = name else { unreachable!() };
            AstExpr::Ident(name)
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> str_lit
    #[inline]
    fn reduce_Expr_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut s = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let AstToken::StrLit(s) = s else { unreachable!() };
            AstExpr::StrLit(s)
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> int_lit
    #[inline]
    fn reduce_Expr_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut n = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let AstToken::Int(n) = n else { unreachable!() };
            AstExpr::Int(n)
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> lparen Expr rparen
    #[inline]
    fn reduce_Expr_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = e;
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Item+ -> Item
    #[inline]
    fn reduce__ItemPlusInner6_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Item+ -> Item+ Item
    #[inline]
    fn reduce__ItemPlusInner6_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Item+ -> Item+
    #[inline]
    fn reduce__ItemPlus7_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Param, comma, +) -> Param
    #[inline]
    fn reduce__ParamSepPlusInner8_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Param, comma, +) -> $sep(Param, comma, +) comma Param
    #[inline]
    fn reduce__ParamSepPlusInner8_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant7(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Param, comma, *) -> $sep(Param, comma, +)
    #[inline]
    fn reduce__ParamSepStar9_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant7(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Param, comma, *) ->
    #[inline]
    fn reduce__ParamSepStar9_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(arrow, ident) -> arrow ident
    #[inline]
    fn reduce__Group10_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__terminals(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(arrow, ident)? -> (arrow, ident)
    #[inline]
    fn reduce___Group10Question11_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(arrow, ident)? ->
    #[inline]
    fn reduce___Group10Question11_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///[^rbracket]+ -> [^rbracket]
    #[inline]
    fn reduce___TermSet12PlusInner13_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///[^rbracket]+ -> [^rbracket]+ [^rbracket]
    #[inline]
    fn reduce___TermSet12PlusInner13_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant9(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant9(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///[^rbracket]+ -> [^rbracket]+
    #[inline]
    fn reduce___TermSet12Plus14_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant9(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt+ -> Stmt
    #[inline]
    fn reduce__StmtPlusInner15_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt+ -> Stmt+ Stmt
    #[inline]
    fn reduce__StmtPlusInner15_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant4(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Stmt* -> Stmt+
    #[inline]
    fn reduce__StmtStar16_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt* ->
    #[inline]
    fn reduce__StmtStar16_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(colon, ident) -> colon ident
    #[inline]
    fn reduce__Group17_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__terminals(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(colon, ident)? -> (colon, ident)
    #[inline]
    fn reduce___Group17Question18_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(colon, ident)? ->
    #[inline]
    fn reduce___Group17Question18_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr? -> Expr
    #[inline]
    fn reduce__ExprQuestion19_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant10(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr? ->
    #[inline]
    fn reduce__ExprQuestion19_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant10(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Block) -> kw_else Block
    #[inline]
    fn reduce__Group20_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Block)? -> (kw_else, Block)
    #[inline]
    fn reduce___Group20Question21_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Block)? ->
    #[inline]
    fn reduce___Group20Question21_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, +) -> Expr
    #[inline]
    fn reduce__ExprSepPlusInner22_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant12(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
    #[inline]
    fn reduce__ExprSepPlusInner22_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant12(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant12(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Expr, comma, *) -> $sep(Expr, comma, +)
    #[inline]
    fn reduce__ExprSepStar23_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant12(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant12(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant12(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, *) ->
    #[inline]
    fn reduce__ExprSepStar23_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<AstToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant12(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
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
impl ::rusty_lr::parser::semantic_value::SemanticValue for Data {
    type Term = AstToken;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = ();
    type Location = ::rusty_lr::DefaultLocation;
    const ELIDE_NOOP_LOCATION_STACK: bool = <::rusty_lr::DefaultLocation as ::rusty_lr::Location>::IS_NOOP;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(term: Self::Term) -> Self {
        Self::__terminals(term)
    }
    fn reduce_action(
        data_stack: &mut Vec<Self>,
        location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        push_data: bool,
        rule_index: usize,
        lookahead: &::rusty_lr::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), Self::ReduceActionError> {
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
            20usize => {
                Self::reduce__ItemPlus7_0(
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
            23usize => {
                Self::reduce__ParamSepStar9_0(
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
            54usize => {
                Self::reduce___TermSet12Plus14_0(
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
            57usize => {
                Self::reduce__StmtStar16_0(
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
            69usize => {
                Self::reduce__ExprSepStar23_0(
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
    fn fold_init(data_stack: &mut Vec<Self>, rule_index: usize) {
        match rule_index {
            18usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant2(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant1(__res));
            }
            21usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant3(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant7(__res));
            }
            52usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant9(__res));
            }
            55usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant4(__res));
            }
            67usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant6(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant12(__res));
            }
            _ => unreachable!("Invalid fold_init rule: {}", rule_index),
        }
    }
    #[inline]
    fn fold_append(data_stack: &mut Vec<Self>, rule_index: usize, pop_extra: usize) {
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
                    Self::__variant1(__vec) => __vec.push(__elem),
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
                    Self::__variant7(__vec) => __vec.push(__elem),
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
                    Self::__variant9(__vec) => __vec.push(__elem),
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
                    Self::__variant4(__vec) => __vec.push(__elem),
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
                    Self::__variant12(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
    }
}
/// A lightweight parser struct that references the static parser tables and production rules.
///
/// Since this struct only holds `'static` references to shared, read-only static parser tables,
/// it is extremely cheap to instantiate, copy, or clone, and takes very little space.
#[allow(unused_braces, unused_parens, unused_variables, non_snake_case, unused_mut)]
#[derive(Clone, Copy)]
pub struct Parser;
unsafe impl ::std::marker::Send for Parser {}
unsafe impl ::std::marker::Sync for Parser {}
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
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                static RULE_NAMES: &[u32] = &[
                    0, 1, 1, 2, 3, 4, 4, 4, 4, 5, 5, 5, 5, 5, 5, 5, 5, 5, 6, 6, 7, 8, 8,
                    9, 9, 10, 11, 11, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
                    12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 13, 13, 14, 15, 15, 16,
                    16, 17, 18, 18, 19, 19, 20, 21, 21, 22, 22, 23, 23, 24,
                ];
                static RULE_LENGTHS: &[u32] = &[
                    1, 7, 5, 3, 3, 6, 3, 4, 2, 3, 3, 3, 3, 4, 1, 1, 1, 3, 1, 2, 1, 1, 3,
                    1, 0, 2, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 2, 1, 0, 2, 1, 0, 1, 0, 2, 1, 0, 1, 3,
                    1, 0, 3,
                ];
                static SHIFT_TERM_DATA: &[u32] = &[
                    2147516443, 65536, 2162693, 2147614726, 262159, 2147614726, 360458,
                    393234, 2147909638, 524299, 557057, 1540098, 1605636, 2148270086,
                    2148335623, 2148368392, 917513, 2148073478, 622609, 2148139014,
                    753683, 2148270086, 2148335623, 2148368392, 917513, 819209,
                    2148270086, 2148335623, 2148368392, 917513, 2148270086, 2148335623,
                    2148368392, 917513, 983060, 1179669, 1048598, 1114135, 2148270086,
                    2148335623, 2148368392, 917513, 1048598, 1114135, 2148270086,
                    2148335623, 2148368392, 917513, 2148270086, 2148335623, 2148368392,
                    917513, 2148270086, 2148335623, 2148368392, 917513, 1048598, 1114135,
                    1277967, 2148270086, 2148335623, 2148368392, 917513, 983060, 1179669,
                    1048598, 1114135, 1376266, 1441802, 983060, 1179669, 1048598,
                    1114135, 1507344, 983060, 1179669, 1048598, 1114135, 2148270086,
                    2148335623, 2148368392, 917513, 524299, 983060, 1179669, 1048598,
                    1114135, 2148270086, 2148335623, 2148368392, 917513, 983060, 1179669,
                    1048598, 1114135, 1703952, 1802256, 983060, 1179669, 1048598,
                    1114135, 557057, 1540098, 1605636, 2148270086, 2148335623,
                    2148368392, 917513, 1933324, 1998851, 524299, 2195469, 2149711872,
                    2149711873, 2149711874, 2149711875, 2149711876, 2149711877,
                    2149711878, 2149711879, 2149711880, 2149711881, 2149711882,
                    2149711883, 2149711884, 2149711885, 2149711887, 2149711888,
                    2149711889, 2149711890, 2149711891, 2149711892, 2149711893,
                    2149711894, 2149711895, 2149711896, 2149777408, 2149777409,
                    2149777410, 2149777411, 2149777412, 2149777413, 2149777414,
                    2149777415, 2149777416, 2149777417, 2149777418, 2149777419,
                    2149777420, 2149777421, 2149777423, 2149777424, 2149777425,
                    2149777426, 2149777427, 2149777428, 2149777429, 2149777430,
                    2149777431, 2149777432, 2149908506, 65536, 2162693,
                ];
                static SHIFT_TERM_OFFSETS: &[u32] = &[
                    0, 1, 3, 3, 4, 4, 4, 4, 5, 6, 6, 7, 8, 9, 9, 9, 10, 17, 18, 19, 20,
                    20, 20, 21, 25, 26, 30, 30, 30, 34, 38, 42, 44, 48, 48, 52, 52, 56,
                    58, 59, 63, 67, 68, 68, 73, 73, 78, 78, 82, 87, 91, 95, 96, 96, 96,
                    101, 101, 108, 108, 109, 109, 110, 111, 111, 111, 111, 111, 112, 136,
                    136, 160, 160, 160, 160, 161, 161, 161, 163, 163,
                ];
                static SHIFT_NONTERM_DATA: &[u32] = &[
                    2149875712, 2149941249, 2149974022, 2149875719, 2147680258,
                    2147713032, 2147811337, 2147778562, 2147942410, 2147975179,
                    2149613571, 2149220356, 2149253125, 2149318671, 2149384208,
                    2148171793, 2148204562, 2148958213, 2148433925, 2148728854,
                    2148827159, 2148892677, 2148499461, 2148564997, 2148630533,
                    2148696069, 2148794373, 2149056517, 2149449731, 2149122053,
                    2149154835, 2149351428, 2149253125, 2149548052, 2149580821,
                    2149515267, 2149711884, 2149744653, 2149810190, 2149777420,
                    2150006785,
                ];
                static SHIFT_NONTERM_OFFSETS: &[u32] = &[
                    0, 0, 4, 4, 7, 7, 7, 7, 7, 8, 8, 8, 10, 10, 10, 10, 11, 15, 15, 17,
                    17, 17, 17, 17, 18, 18, 21, 21, 21, 22, 22, 23, 23, 24, 24, 25, 25,
                    26, 26, 26, 27, 27, 27, 27, 27, 27, 27, 27, 28, 29, 31, 31, 31, 31,
                    31, 31, 31, 33, 33, 33, 33, 35, 36, 36, 36, 36, 36, 36, 39, 39, 40,
                    40, 40, 40, 40, 40, 40, 41, 41,
                ];
                static REDUCE_DATA: &[u32] = &[
                    10, 1, 24, 10, 1, 3, 15, 1, 3, 10, 1, 21, 15, 1, 21, 10, 1, 23, 10,
                    1, 22, 15, 1, 22, 11, 1, 27, 11, 1, 25, 11, 1, 26, 12, 1, 58, 19, 1,
                    61, 19, 1, 59, 19, 1, 60, 10, 1, 14, 11, 1, 14, 15, 1, 14, 16, 1, 14,
                    20, 1, 14, 21, 1, 14, 22, 1, 14, 23, 1, 14, 10, 1, 70, 10, 1, 15, 11,
                    1, 15, 15, 1, 15, 16, 1, 15, 20, 1, 15, 21, 1, 15, 22, 1, 15, 23, 1,
                    15, 10, 1, 16, 11, 1, 16, 15, 1, 16, 16, 1, 16, 20, 1, 16, 21, 1, 16,
                    22, 1, 16, 23, 1, 16, 10, 1, 67, 15, 1, 67, 10, 1, 9, 11, 1, 9, 15,
                    1, 9, 16, 1, 9, 20, 1, 9, 21, 1, 9, 10, 1, 11, 11, 1, 11, 15, 1, 11,
                    16, 1, 11, 20, 1, 11, 21, 1, 11, 22, 1, 11, 23, 1, 11, 10, 1, 12, 11,
                    1, 12, 15, 1, 12, 16, 1, 12, 20, 1, 12, 21, 1, 12, 22, 1, 12, 23, 1,
                    12, 10, 1, 10, 11, 1, 10, 15, 1, 10, 16, 1, 10, 20, 1, 10, 21, 1, 10,
                    10, 1, 69, 10, 1, 68, 15, 1, 68, 10, 1, 13, 11, 1, 13, 15, 1, 13, 16,
                    1, 13, 20, 1, 13, 21, 1, 13, 22, 1, 13, 23, 1, 13, 10, 1, 17, 11, 1,
                    17, 15, 1, 17, 16, 1, 17, 20, 1, 17, 21, 1, 17, 22, 1, 17, 23, 1, 17,
                    1, 1, 5, 2, 1, 5, 4, 1, 5, 6, 1, 5, 7, 1, 5, 8, 1, 5, 9, 1, 5, 12, 1,
                    5, 16, 1, 63, 16, 1, 62, 1, 1, 6, 2, 1, 6, 4, 1, 6, 6, 1, 6, 7, 1, 6,
                    8, 1, 6, 9, 1, 6, 12, 1, 6, 1, 1, 55, 2, 1, 55, 4, 1, 55, 6, 1, 55,
                    7, 1, 55, 8, 1, 55, 9, 1, 55, 12, 1, 55, 1, 1, 8, 2, 1, 8, 4, 1, 8,
                    6, 1, 8, 7, 1, 8, 8, 1, 8, 9, 1, 8, 12, 1, 8, 12, 1, 57, 1, 1, 56, 2,
                    1, 56, 4, 1, 56, 6, 1, 56, 7, 1, 56, 8, 1, 56, 9, 1, 56, 12, 1, 56,
                    0, 1, 4, 1, 1, 4, 2, 1, 4, 3, 1, 4, 4, 1, 4, 5, 1, 4, 6, 1, 4, 7, 1,
                    4, 8, 1, 4, 9, 1, 4, 12, 1, 4, 26, 1, 4, 1, 1, 66, 2, 1, 66, 4, 1,
                    66, 6, 1, 66, 7, 1, 66, 8, 1, 66, 9, 1, 66, 12, 1, 66, 1, 1, 64, 2,
                    1, 64, 4, 1, 64, 6, 1, 64, 7, 1, 64, 8, 1, 64, 9, 1, 64, 12, 1, 64,
                    1, 1, 65, 2, 1, 65, 4, 1, 65, 6, 1, 65, 7, 1, 65, 8, 1, 65, 9, 1, 65,
                    12, 1, 65, 1, 1, 7, 2, 1, 7, 4, 1, 7, 6, 1, 7, 7, 1, 7, 8, 1, 7, 9,
                    1, 7, 12, 1, 7, 0, 1, 1, 5, 1, 1, 26, 1, 1, 0, 1, 52, 1, 1, 52, 2, 1,
                    52, 3, 1, 52, 4, 1, 52, 5, 1, 52, 6, 1, 52, 7, 1, 52, 8, 1, 52, 9, 1,
                    52, 10, 1, 52, 11, 1, 52, 12, 1, 52, 13, 1, 52, 14, 1, 52, 15, 1, 52,
                    16, 1, 52, 17, 1, 52, 18, 1, 52, 19, 1, 52, 20, 1, 52, 21, 1, 52, 22,
                    1, 52, 23, 1, 52, 24, 1, 52, 14, 1, 54, 0, 1, 53, 1, 1, 53, 2, 1, 53,
                    3, 1, 53, 4, 1, 53, 5, 1, 53, 6, 1, 53, 7, 1, 53, 8, 1, 53, 9, 1, 53,
                    10, 1, 53, 11, 1, 53, 12, 1, 53, 13, 1, 53, 14, 1, 53, 15, 1, 53, 16,
                    1, 53, 17, 1, 53, 18, 1, 53, 19, 1, 53, 20, 1, 53, 21, 1, 53, 22, 1,
                    53, 23, 1, 53, 24, 1, 53, 0, 1, 2, 5, 1, 2, 26, 1, 2, 0, 1, 18, 5, 1,
                    18, 26, 1, 18, 26, 1, 20, 0, 1, 19, 5, 1, 19, 26, 1, 19,
                ];
                static REDUCE_OFFSETS: &[u32] = &[
                    0, 0, 0, 0, 3, 3, 9, 15, 18, 18, 24, 24, 27, 27, 30, 33, 33, 36, 36,
                    39, 39, 42, 45, 45, 45, 69, 72, 96, 120, 120, 126, 126, 144, 144,
                    168, 168, 192, 192, 210, 213, 213, 219, 219, 243, 243, 267, 267, 291,
                    291, 291, 294, 297, 297, 321, 345, 345, 369, 372, 396, 396, 432, 456,
                    456, 480, 504, 528, 537, 537, 537, 612, 615, 690, 690, 699, 699, 699,
                    708, 711, 720,
                ];
                let num_rules = 72usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(RULE_NAMES[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: RULE_LENGTHS[i] as usize,
                        });
                }
                let num_states = 78usize;
                let mut state_rows = Vec::with_capacity(num_states);
                for i in 0..num_states {
                    let term_start = SHIFT_TERM_OFFSETS[i] as usize;
                    let term_end = SHIFT_TERM_OFFSETS[i + 1] as usize;
                    let mut shift_goto_map_term = Vec::with_capacity(
                        term_end - term_start,
                    );
                    for idx in term_start..term_end {
                        let val = SHIFT_TERM_DATA[idx];
                        let term_class = TerminalClasses::from_usize(
                            (val & 0x7fff) as usize,
                        );
                        let state = ((val >> 15) & 0xffff) as usize;
                        let push = (val >> 31) != 0;
                        shift_goto_map_term
                            .push((
                                term_class,
                                ::rusty_lr::parser::table::IntermediateShift::new(
                                    state,
                                    push,
                                ),
                            ));
                    }
                    let nonterm_start = SHIFT_NONTERM_OFFSETS[i] as usize;
                    let nonterm_end = SHIFT_NONTERM_OFFSETS[i + 1] as usize;
                    let mut shift_goto_map_nonterm = Vec::with_capacity(
                        nonterm_end - nonterm_start,
                    );
                    for idx in nonterm_start..nonterm_end {
                        let val = SHIFT_NONTERM_DATA[idx];
                        let nonterm = NonTerminals::from_usize((val & 0x7fff) as usize);
                        let state = ((val >> 15) & 0xffff) as usize;
                        let push = (val >> 31) != 0;
                        shift_goto_map_nonterm
                            .push((
                                nonterm,
                                ::rusty_lr::parser::table::IntermediateShift::new(
                                    state,
                                    push,
                                ),
                            ));
                    }
                    let reduce_start = REDUCE_OFFSETS[i] as usize;
                    let reduce_end = REDUCE_OFFSETS[i + 1] as usize;
                    let mut reduce_map = Vec::new();
                    let mut shift_first_terms = Vec::new();
                    let mut idx = reduce_start;
                    while idx < reduce_end {
                        let term_val = REDUCE_DATA[idx];
                        let term_class = TerminalClasses::from_usize(
                            (term_val & 0x7fff) as usize,
                        );
                        if (term_val >> 31) != 0 {
                            shift_first_terms.push(term_class);
                        }
                        let len = REDUCE_DATA[idx + 1] as usize;
                        let mut rules = Vec::with_capacity(len);
                        for r_idx in 0..len {
                            rules.push(REDUCE_DATA[idx + 2 + r_idx] as usize);
                        }
                        reduce_map.push((term_class, rules));
                        idx += 2 + len;
                    }
                    let intermediate = ::rusty_lr::parser::state::IntermediateState {
                        shift_goto_map_term,
                        shift_goto_map_nonterm,
                        reduce_map,
                        shift_first_terms,
                        chain: None,
                        ruleset: Vec::new(),
                    };
                    state_rows.push(intermediate);
                }
                static CHAIN_STATE_META: &[u16] = &[2, 3, 2, 4, 5, 2, 71, 72, 2];
                static CHAIN_STEPS: &[u16] = &[32774, 9, 17, 32774, 14, 16];
                let mut chain_step_cursor = 0usize;
                for meta in CHAIN_STATE_META.chunks_exact(3) {
                    let state_idx = meta[0] as usize;
                    let target = meta[1] as usize;
                    let len = meta[2] as usize;
                    let mut steps = Vec::with_capacity(len);
                    for &raw in &CHAIN_STEPS[chain_step_cursor..chain_step_cursor + len]
                    {
                        let term_class = TerminalClasses::from_usize(
                            (raw & 0x7fff) as usize,
                        );
                        let push = (raw >> 15) != 0;
                        steps.push((term_class, push));
                    }
                    chain_step_cursor += len;
                    state_rows[state_idx].chain = Some(::rusty_lr::parser::state::IntermediateChain {
                        steps,
                        target,
                    });
                }
                ::rusty_lr::parser::table::IntermediateTables {
                    state_rows,
                    rules,
                }
                    .into()
            })
    }
    #[doc(hidden)]
    fn __rusty_lr_parser_version() -> (usize, usize, usize) {
        (5, 0, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (2, 0, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (5, 0, 0)
    }
}

// ==============================Generated Codes End===============================
        