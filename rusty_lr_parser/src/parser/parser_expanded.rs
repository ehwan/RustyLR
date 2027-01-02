// ================================User Codes Begin================================
use crate::parser::args::AllowTarget;
use crate::parser::args::GrammarArgs;
use crate::parser::args::IdentOrLiteral;
use crate::parser::args::PatternArgs;
use crate::parser::args::PrecDPrecArgs;
use crate::parser::args::RecoveredError;
use crate::parser::args::RuleDefArgs;
use crate::parser::args::RuleLineArgs;
use crate::parser::lexer::Lexed;
use crate::parser::location::Located;
use crate::parser::location::Location;
use crate::terminalset::TerminalSet;
use crate::terminalset::TerminalSetItem;
use proc_macro2::Group;
use proc_macro2::TokenStream;
use quote::ToTokens;
use rusty_lr_core::production::Associativity;
use std::boxed::Box;
type Parsed<T> = (T, Vec<RecoveredError>);
fn collect_parsed<T>(
    items: impl IntoIterator<Item = Parsed<T>>,
    issues: &mut Vec<RecoveredError>,
) -> Vec<T> {
    items
        .into_iter()
        .map(|(value, errors)| {
            issues.extend(errors);
            value
        })
        .collect()
}

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 44
# of states: 211

0: Rule -> ident RuleType colon RuleLines semicolon
1: Rule -> ident RuleType colon RuleLines error semicolon
2: RuleType -> parengroup
3: RuleType ->
4: RuleLines -> RuleLines pipe RuleLine
5: RuleLines -> RuleLine
6: RuleLine -> MappedSymbol* PrecDef* Action
7: PrecDef -> percent prec IdentOrLiteral
8: PrecDef -> percent prec error
9: PrecDef -> percent dprec int_literal
10: PrecDef -> percent dprec error
11: PrecDef -> percent error
12: MappedSymbol -> Pattern
13: MappedSymbol -> ident equal Pattern
14: MappedSymbol -> ident equal error
15: TerminalSetItem -> ident
16: TerminalSetItem -> ident minus ident
17: TerminalSetItem -> ident minus error
18: TerminalSetItem -> char_literal
19: TerminalSetItem -> char_literal minus char_literal
20: TerminalSetItem -> char_literal minus error
21: TerminalSetItem -> byte_literal
22: TerminalSetItem -> byte_literal minus byte_literal
23: TerminalSetItem -> byte_literal minus error
24: TerminalSet -> lbracket caret? TerminalSetItem* rbracket
25: TerminalSet -> lbracket caret? error rbracket
26: TerminalSet -> dot
27: Pattern -> ident
28: Pattern -> Pattern bounds
29: Pattern -> Pattern bounds question
30: Pattern -> Pattern plus
31: Pattern -> Pattern plus question
32: Pattern -> Pattern star
33: Pattern -> Pattern star question
34: Pattern -> Pattern question
35: Pattern -> Pattern question question
36: Pattern -> Pattern exclamation
37: Pattern -> TerminalSet
38: Pattern -> lparen $sep(Pattern*, pipe, +) rparen
39: Pattern -> lparen error rparen
40: Pattern -> byte_literal
41: Pattern -> byte_str_literal
42: Pattern -> char_literal
43: Pattern -> str_literal
44: Pattern -> Pattern minus Pattern
45: Pattern -> dollar ident lparen Pattern comma Pattern SepOptions rparen
46: SepOptions -> comma?
47: SepOptions -> comma SepTrailing
48: SepOptions -> comma SepQuantifier
49: SepOptions -> comma SepQuantifier comma SepTrailing
50: SepOptions -> error
51: SepOptions -> comma error
52: SepOptions -> comma SepQuantifier comma error
53: SepQuantifier -> plus question?
54: SepQuantifier -> star question?
55: SepTrailing -> ident
56: Action -> bracegroup
57: Action -> error
58: Action ->
59: IdentOrLiteral -> ident
60: IdentOrLiteral -> byte_literal
61: IdentOrLiteral -> char_literal
62: AllowTarget -> ident
63: AllowTarget -> dollar
64: AllowTarget -> byte_literal
65: AllowTarget -> char_literal
66: AllowTarget -> char_literal minus char_literal
67: AllowTarget -> byte_literal minus byte_literal
68: AllowTarget -> TerminalSet
69: RustCode -> [^semicolon]+
70: Prefix ->
71: Prefix -> Grammar
72: Grammar -> Prefix Rule
73: Grammar -> Prefix percent token ident RustCode semicolon
74: Grammar -> Prefix percent token ident semicolon
75: Grammar -> Prefix percent token error semicolon
76: Grammar -> Prefix percent merge ident Action semicolon
77: Grammar -> Prefix percent merge error semicolon
78: Grammar -> Prefix percent start ident semicolon
79: Grammar -> Prefix percent start error semicolon
80: Grammar -> Prefix percent tokentype RustCode semicolon
81: Grammar -> Prefix percent tokentype semicolon
82: Grammar -> Prefix percent left IdentOrLiteral+ semicolon
83: Grammar -> Prefix percent left error semicolon
84: Grammar -> Prefix percent right IdentOrLiteral+ semicolon
85: Grammar -> Prefix percent right error semicolon
86: Grammar -> Prefix percent precedence IdentOrLiteral+ semicolon
87: Grammar -> Prefix percent precedence error semicolon
88: Grammar -> Prefix percent errortype RustCode semicolon
89: Grammar -> Prefix percent errortype semicolon
90: Grammar -> Prefix percent moduleprefix RustCode semicolon
91: Grammar -> Prefix percent moduleprefix semicolon
92: Grammar -> Prefix percent lalr semicolon
93: Grammar -> Prefix percent lalr error semicolon
94: Grammar -> Prefix percent optimize ident semicolon
95: Grammar -> Prefix percent optimize error semicolon
96: Grammar -> Prefix percent location RustCode semicolon
97: Grammar -> Prefix percent location semicolon
98: Grammar -> Prefix percent deny ident semicolon
99: Grammar -> Prefix percent deny error semicolon
100: Grammar -> Prefix percent allow ident semicolon
101: Grammar -> Prefix percent allow ident lparen AllowTarget rparen semicolon
102: Grammar -> Prefix percent allow ident lparen error rparen semicolon
103: Grammar -> Prefix percent allow error semicolon
104: Grammar -> Prefix percent ident semicolon
105: Grammar -> Prefix percent error semicolon
106: MappedSymbol+ -> MappedSymbol
107: MappedSymbol+ -> MappedSymbol+ MappedSymbol
108: MappedSymbol* -> MappedSymbol+
109: MappedSymbol* ->
110: PrecDef+ -> PrecDef
111: PrecDef+ -> PrecDef+ PrecDef
112: PrecDef* -> PrecDef+
113: PrecDef* ->
114: caret? -> caret
115: caret? ->
116: TerminalSetItem+ -> TerminalSetItem
117: TerminalSetItem+ -> TerminalSetItem+ TerminalSetItem
118: TerminalSetItem* -> TerminalSetItem+
119: TerminalSetItem* ->
120: Pattern+ -> Pattern
121: Pattern+ -> Pattern+ Pattern
122: Pattern* -> Pattern+
123: Pattern* ->
124: $sep(Pattern*, pipe, +) -> Pattern*
125: $sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +) pipe Pattern*
126: $sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +)
127: comma? -> comma
128: comma? ->
129: question? -> question
130: question? ->
131: [^semicolon] -> ident
132: [^semicolon] -> colon
133: [^semicolon] -> pipe
134: [^semicolon] -> percent
135: [^semicolon] -> equal
136: [^semicolon] -> plus
137: [^semicolon] -> star
138: [^semicolon] -> question
139: [^semicolon] -> caret
140: [^semicolon] -> minus
141: [^semicolon] -> exclamation
142: [^semicolon] -> dot
143: [^semicolon] -> dollar
144: [^semicolon] -> comma
145: [^semicolon] -> int_literal
146: [^semicolon] -> byte_literal
147: [^semicolon] -> byte_str_literal
148: [^semicolon] -> char_literal
149: [^semicolon] -> str_literal
150: [^semicolon] -> [other_literal, <Others>]
151: [^semicolon] -> parengroup
152: [^semicolon] -> bracegroup
153: [^semicolon] -> bounds
154: [^semicolon] -> lparen
155: [^semicolon] -> rparen
156: [^semicolon] -> lbracket
157: [^semicolon] -> rbracket
158: [^semicolon] -> left
159: [^semicolon] -> right
160: [^semicolon] -> token
161: [^semicolon] -> merge
162: [^semicolon] -> start
163: [^semicolon] -> tokentype
164: [^semicolon] -> errortype
165: [^semicolon] -> moduleprefix
166: [^semicolon] -> lalr
167: [^semicolon] -> prec
168: [^semicolon] -> precedence
169: [^semicolon] -> optimize
170: [^semicolon] -> dprec
171: [^semicolon] -> location
172: [^semicolon] -> allow
173: [^semicolon] -> deny
174: [^semicolon]+ -> [^semicolon]
175: [^semicolon]+ -> [^semicolon]+ [^semicolon]
176: [^semicolon]+ -> [^semicolon]+
177: IdentOrLiteral+ -> IdentOrLiteral
178: IdentOrLiteral+ -> IdentOrLiteral+ IdentOrLiteral
179: IdentOrLiteral+ -> IdentOrLiteral+
180: Augmented -> VirtualStart(0) Grammar eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr_core::__prelude::*;
/**Parse `Grammar` from an iterator of `Lexed` tokens.

`GrammarContext::new().parse(input)` returns the first successful value or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `Box<GrammarArgs>`
- **Location** `std::ops::Range<usize>`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. `default()` is equivalent. `new_in(allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
#[allow(non_camel_case_types, dead_code)]
pub type GrammarContext<__RustyLRAllocator = ::rusty_lr_core::__prelude::Global> =
    GrammarDfsContext<__RustyLRAllocator>;
#[allow(non_camel_case_types, dead_code)]
///Depth-first context for [`GrammarContext`]. The allocator can be a borrowed handle.
pub type GrammarDfsContext<__RustyLRAllocator = ::rusty_lr_core::__prelude::Global> =
    ::rusty_lr_core::parser::nondeterministic::DfsContext<
        Parser,
        __Data<__RustyLRAllocator>,
        GrammarExtracter,
        u8,
        1usize,
        {
            <Data as ::rusty_lr_core::parser::semantic_value::SemanticValue>::HAS_LIST_FOLDS
                as usize
        },
    >;
#[allow(non_camel_case_types, dead_code)]
pub type Rule = ::rusty_lr_core::production::Production<TerminalClasses, NonTerminals>;
#[allow(non_camel_case_types, dead_code)]
/// A parsing failure, either `Failure::Syntax` with [`SyntaxError`] diagnostics or `Failure::Allocation`.
///
/// Use `kind()` to classify the failure and `as_syntax()` to borrow the diagnostics.
/// `input_index()` gives the zero-based token index. For allocation failures and
/// invalid contexts, `input_index()`, `location()` and `term()` all return `None`.
///
/// Check each `parse_all` item for a late allocation failure.
/// Call `reset()` before reusing the context.
pub type ParseError<__RustyLRAllocator = ::rusty_lr_core::__prelude::Global> =
    ::rusty_lr_core::parser::Failure<SyntaxError<__RustyLRAllocator>>;
#[allow(unused_imports)]
use ::rusty_lr_core::parser::allocation::PushValue as _;
#[allow(dead_code)]
/**Diagnostics carried by `Failure::Syntax` in [`ParseError`].

At a failing position, `term()` identifies the `Lexed` token or EOF. `location()` borrows the location of type `std::ops::Range<usize>`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr_core::DefaultReduceActionError`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr_core::__prelude::Global> =
    ::rusty_lr_core::parser::nondeterministic::ParseError<
        Lexed,
        std::ops::Range<usize>,
        ::rusty_lr_core::DefaultReduceActionError,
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
    ::core::cmp::Ord,
)]
#[repr(usize)]
pub enum TerminalClasses {
    ident,
    TermClass1,
    colon,
    pipe,
    percent,
    equal,
    caret,
    dot,
    dollar,
    comma,
    int_literal,
    byte_literal,
    byte_str_literal,
    char_literal,
    str_literal,
    parengroup,
    bracegroup,
    lparen,
    rparen,
    lbracket,
    rbracket,
    left,
    right,
    token,
    merge,
    start,
    tokentype,
    errortype,
    moduleprefix,
    lalr,
    prec,
    precedence,
    optimize,
    dprec,
    location,
    allow,
    deny,
    semicolon,
    plus,
    star,
    question,
    exclamation,
    bounds,
    minus,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 47usize, "Terminal class index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::rusty_lr_core::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = Lexed;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::ident => "ident",
            TerminalClasses::TermClass1 => "[other_literal, <Others>]",
            TerminalClasses::colon => "colon",
            TerminalClasses::pipe => "pipe",
            TerminalClasses::percent => "percent",
            TerminalClasses::equal => "equal",
            TerminalClasses::caret => "caret",
            TerminalClasses::dot => "dot",
            TerminalClasses::dollar => "dollar",
            TerminalClasses::comma => "comma",
            TerminalClasses::int_literal => "int_literal",
            TerminalClasses::byte_literal => "byte_literal",
            TerminalClasses::byte_str_literal => "byte_str_literal",
            TerminalClasses::char_literal => "char_literal",
            TerminalClasses::str_literal => "str_literal",
            TerminalClasses::parengroup => "parengroup",
            TerminalClasses::bracegroup => "bracegroup",
            TerminalClasses::lparen => "lparen",
            TerminalClasses::rparen => "rparen",
            TerminalClasses::lbracket => "lbracket",
            TerminalClasses::rbracket => "rbracket",
            TerminalClasses::left => "left",
            TerminalClasses::right => "right",
            TerminalClasses::token => "token",
            TerminalClasses::merge => "merge",
            TerminalClasses::start => "start",
            TerminalClasses::tokentype => "tokentype",
            TerminalClasses::errortype => "errortype",
            TerminalClasses::moduleprefix => "moduleprefix",
            TerminalClasses::lalr => "lalr",
            TerminalClasses::prec => "prec",
            TerminalClasses::precedence => "precedence",
            TerminalClasses::optimize => "optimize",
            TerminalClasses::dprec => "dprec",
            TerminalClasses::location => "location",
            TerminalClasses::allow => "allow",
            TerminalClasses::deny => "deny",
            TerminalClasses::semicolon => "semicolon",
            TerminalClasses::plus => "plus",
            TerminalClasses::star => "star",
            TerminalClasses::question => "question",
            TerminalClasses::exclamation => "exclamation",
            TerminalClasses::bounds => "bounds",
            TerminalClasses::minus => "minus",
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
            Lexed::Ident(ident) => TerminalClasses::ident,
            Lexed::Colon(_) => TerminalClasses::colon,
            Lexed::Semicolon(_) => TerminalClasses::semicolon,
            Lexed::Pipe(_) => TerminalClasses::pipe,
            Lexed::Percent(_) => TerminalClasses::percent,
            Lexed::Equal(_) => TerminalClasses::equal,
            Lexed::Plus(_) => TerminalClasses::plus,
            Lexed::Star(_) => TerminalClasses::star,
            Lexed::Question(_) => TerminalClasses::question,
            Lexed::Caret(_) => TerminalClasses::caret,
            Lexed::Minus(_) => TerminalClasses::minus,
            Lexed::Exclamation(_) => TerminalClasses::exclamation,
            Lexed::Dot(_) => TerminalClasses::dot,
            Lexed::Dollar(_) => TerminalClasses::dollar,
            Lexed::Comma(_) => TerminalClasses::comma,
            Lexed::IntLiteral(_) => TerminalClasses::int_literal,
            Lexed::ByteLiteral(_) => TerminalClasses::byte_literal,
            Lexed::ByteStrLiteral(_) => TerminalClasses::byte_str_literal,
            Lexed::CharLiteral(_) => TerminalClasses::char_literal,
            Lexed::StrLiteral(_) => TerminalClasses::str_literal,
            Lexed::OtherLiteral(_) => TerminalClasses::TermClass1,
            Lexed::ParenGroup(parengroup) => TerminalClasses::parengroup,
            Lexed::BraceGroup(bracegroup) => TerminalClasses::bracegroup,
            Lexed::Bounds(_, _) => TerminalClasses::bounds,
            Lexed::LParen => TerminalClasses::lparen,
            Lexed::RParen => TerminalClasses::rparen,
            Lexed::LBracket => TerminalClasses::lbracket,
            Lexed::RBracket => TerminalClasses::rbracket,
            Lexed::Left(_) => TerminalClasses::left,
            Lexed::Right(_) => TerminalClasses::right,
            Lexed::Token(_) => TerminalClasses::token,
            Lexed::Merge(_) => TerminalClasses::merge,
            Lexed::Start(_) => TerminalClasses::start,
            Lexed::TokenType(_) => TerminalClasses::tokentype,
            Lexed::ErrorType(_) => TerminalClasses::errortype,
            Lexed::ModulePrefix(_) => TerminalClasses::moduleprefix,
            Lexed::Lalr(_) => TerminalClasses::lalr,
            Lexed::Prec(_) => TerminalClasses::prec,
            Lexed::Precedence(_) => TerminalClasses::precedence,
            Lexed::Optimize(_) => TerminalClasses::optimize,
            Lexed::DPrec(_) => TerminalClasses::dprec,
            Lexed::Location(_) => TerminalClasses::location,
            Lexed::Allow(_) => TerminalClasses::allow,
            Lexed::Deny(_) => TerminalClasses::deny,
            _ => TerminalClasses::TermClass1,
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
        use ::rusty_lr_core::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
impl ::core::fmt::Debug for TerminalClasses {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr_core::parser::terminalclass::TerminalClass;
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
    ::core::cmp::Ord,
)]
#[repr(usize)]
pub enum NonTerminals {
    Rule,
    RuleType,
    RuleLines,
    RuleLine,
    PrecDef,
    MappedSymbol,
    TerminalSetItem,
    TerminalSet,
    Pattern,
    SepOptions,
    SepQuantifier,
    SepTrailing,
    Action,
    IdentOrLiteral,
    AllowTarget,
    RustCode,
    Prefix,
    Grammar,
    _MappedSymbolPlusInner18,
    _MappedSymbolStar19,
    _PrecDefPlusInner20,
    _PrecDefStar21,
    _caretQuestion22,
    _TerminalSetItemPlusInner23,
    _TerminalSetItemStar24,
    _PatternPlusInner25,
    _PatternStar26,
    __PatternStar26SepPlusInner27,
    __PatternStar26SepPlus28,
    _commaQuestion29,
    _questionQuestion30,
    _TermSet31,
    __TermSet31PlusInner32,
    __TermSet31Plus33,
    _IdentOrLiteralPlusInner34,
    _IdentOrLiteralPlus35,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 37usize, "Non-terminal index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::core::fmt::Display for NonTerminals {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr_core::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl ::core::fmt::Debug for NonTerminals {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr_core::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl ::rusty_lr_core::parser::nonterminal::NonTerminal for NonTerminals {
    fn as_str(&self) -> &'static str {
        match self {
            NonTerminals::Rule => "Rule",
            NonTerminals::RuleType => "RuleType",
            NonTerminals::RuleLines => "RuleLines",
            NonTerminals::RuleLine => "RuleLine",
            NonTerminals::PrecDef => "PrecDef",
            NonTerminals::MappedSymbol => "MappedSymbol",
            NonTerminals::TerminalSetItem => "TerminalSetItem",
            NonTerminals::TerminalSet => "TerminalSet",
            NonTerminals::Pattern => "Pattern",
            NonTerminals::SepOptions => "SepOptions",
            NonTerminals::SepQuantifier => "SepQuantifier",
            NonTerminals::SepTrailing => "SepTrailing",
            NonTerminals::Action => "Action",
            NonTerminals::IdentOrLiteral => "IdentOrLiteral",
            NonTerminals::AllowTarget => "AllowTarget",
            NonTerminals::RustCode => "RustCode",
            NonTerminals::Prefix => "Prefix",
            NonTerminals::Grammar => "Grammar",
            NonTerminals::_MappedSymbolPlusInner18 => "MappedSymbol+",
            NonTerminals::_MappedSymbolStar19 => "MappedSymbol*",
            NonTerminals::_PrecDefPlusInner20 => "PrecDef+",
            NonTerminals::_PrecDefStar21 => "PrecDef*",
            NonTerminals::_caretQuestion22 => "caret?",
            NonTerminals::_TerminalSetItemPlusInner23 => "TerminalSetItem+",
            NonTerminals::_TerminalSetItemStar24 => "TerminalSetItem*",
            NonTerminals::_PatternPlusInner25 => "Pattern+",
            NonTerminals::_PatternStar26 => "Pattern*",
            NonTerminals::__PatternStar26SepPlusInner27 => "$sep(Pattern*, pipe, +)",
            NonTerminals::__PatternStar26SepPlus28 => "$sep(Pattern*, pipe, +)",
            NonTerminals::_commaQuestion29 => "comma?",
            NonTerminals::_questionQuestion30 => "question?",
            NonTerminals::_TermSet31 => "[^semicolon]",
            NonTerminals::__TermSet31PlusInner32 => "[^semicolon]+",
            NonTerminals::__TermSet31Plus33 => "[^semicolon]+",
            NonTerminals::_IdentOrLiteralPlusInner34 => "IdentOrLiteral+",
            NonTerminals::_IdentOrLiteralPlus35 => "IdentOrLiteral+",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr_core::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Rule => None,
            NonTerminals::RuleType => None,
            NonTerminals::RuleLines => None,
            NonTerminals::RuleLine => None,
            NonTerminals::PrecDef => None,
            NonTerminals::MappedSymbol => None,
            NonTerminals::TerminalSetItem => None,
            NonTerminals::TerminalSet => None,
            NonTerminals::Pattern => None,
            NonTerminals::SepOptions => None,
            NonTerminals::SepQuantifier => None,
            NonTerminals::SepTrailing => None,
            NonTerminals::Action => None,
            NonTerminals::IdentOrLiteral => None,
            NonTerminals::AllowTarget => None,
            NonTerminals::RustCode => None,
            NonTerminals::Prefix => None,
            NonTerminals::Grammar => None,
            NonTerminals::_MappedSymbolPlusInner18 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_MappedSymbolStar19 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_PrecDefPlusInner20 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_PrecDefStar21 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_caretQuestion22 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_TerminalSetItemPlusInner23 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TerminalSetItemStar24 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_PatternPlusInner25 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_PatternStar26 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::__PatternStar26SepPlusInner27 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__PatternStar26SepPlus28 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_commaQuestion29 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_questionQuestion30 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_TermSet31 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::__TermSet31PlusInner32 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__TermSet31Plus33 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_IdentOrLiteralPlusInner34 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_IdentOrLiteralPlus35 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::Augmented => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Augmented)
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
    __RustyLRData13,
    __RustyLRData14,
    __RustyLRData15,
    __RustyLRData16,
    __RustyLRData17,
    __RustyLRData18,
    __RustyLRData19,
    __RustyLRData20,
    __RustyLRData21,
    __RustyLRData22,
    __RustyLRData23,
    __RustyLRData24,
    __RustyLRData25,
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
    __variant13(__RustyLRData13),
    __variant14(__RustyLRData14),
    __variant15(__RustyLRData15),
    __variant16(__RustyLRData16),
    __variant17(__RustyLRData17),
    __variant18(__RustyLRData18),
    __variant19(__RustyLRData19),
    __variant20(__RustyLRData20),
    __variant21(__RustyLRData21),
    __variant22(__RustyLRData22),
    __variant23(__RustyLRData23),
    __variant24(__RustyLRData24),
    __variant25(__RustyLRData25),
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<
    __RustyLRAllocator,
    Lexed,
    ::rusty_lr_core::__prelude::Box<Parsed<RuleDefArgs>, __RustyLRAllocator>,
    Option<Group>,
    Parsed<Vec<RuleLineArgs>>,
    ::rusty_lr_core::__prelude::Box<Parsed<RuleLineArgs>, __RustyLRAllocator>,
    ::rusty_lr_core::__prelude::Box<Parsed<PrecDPrecArgs>, __RustyLRAllocator>,
    ::rusty_lr_core::__prelude::Box<
        Parsed<(Option<Located<String>>, PatternArgs)>,
        __RustyLRAllocator,
    >,
    Parsed<TerminalSetItem>,
    Parsed<TerminalSet>,
    Parsed<PatternArgs>,
    Parsed<(bool, bool, Option<Location>)>,
    (bool, bool),
    Parsed<Option<Location>>,
    Parsed<Option<Group>>,
    IdentOrLiteral,
    Parsed<AllowTarget>,
    TokenStream,
    Box<GrammarArgs>,
    Vec<Parsed<(Option<Located<String>>, PatternArgs)>, __RustyLRAllocator>,
    Vec<Parsed<PrecDPrecArgs>, __RustyLRAllocator>,
    Option<Lexed>,
    Vec<Parsed<TerminalSetItem>, __RustyLRAllocator>,
    Vec<Parsed<PatternArgs>, __RustyLRAllocator>,
    Vec<Vec<Parsed<PatternArgs>, __RustyLRAllocator>, __RustyLRAllocator>,
    Vec<Lexed, __RustyLRAllocator>,
    Vec<IdentOrLiteral, __RustyLRAllocator>,
>;
pub type Data = __Data<::rusty_lr_core::__prelude::Global>;
impl<__RustyLRAllocator: ::rusty_lr_core::__prelude::Allocator + Copy> ::core::fmt::Debug
    for __Data<__RustyLRAllocator>
{
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        match self {
            Self::__Allocator(never, _) => match *never {},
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
            Self::__variant13(..) => f.write_str(stringify!(__variant13)),
            Self::__variant14(..) => f.write_str(stringify!(__variant14)),
            Self::__variant15(..) => f.write_str(stringify!(__variant15)),
            Self::__variant16(..) => f.write_str(stringify!(__variant16)),
            Self::__variant17(..) => f.write_str(stringify!(__variant17)),
            Self::__variant18(..) => f.write_str(stringify!(__variant18)),
            Self::__variant19(..) => f.write_str(stringify!(__variant19)),
            Self::__variant20(..) => f.write_str(stringify!(__variant20)),
            Self::__variant21(..) => f.write_str(stringify!(__variant21)),
            Self::__variant22(..) => f.write_str(stringify!(__variant22)),
            Self::__variant23(..) => f.write_str(stringify!(__variant23)),
            Self::__variant24(..) => f.write_str(stringify!(__variant24)),
            Self::__variant25(..) => f.write_str(stringify!(__variant25)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct GrammarExtracter;
impl<__RustyLRAllocator: ::rusty_lr_core::__prelude::Allocator + Copy>
    ::rusty_lr_core::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
    for GrammarExtracter
{
    type StartType = Box<GrammarArgs>;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: __Data<__RustyLRAllocator>) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            __Data::<__RustyLRAllocator>::__variant17(val) => Some(val),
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
    __RustyLRAllocator: ::rusty_lr_core::__prelude::Allocator + Copy,
> __Data<__RustyLRAllocator> {
    #[inline(always)]
    fn __take__terminals<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Lexed {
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
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<RuleDefArgs> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant1(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant2<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Option<Group> {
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
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<Vec<RuleLineArgs>> {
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
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<RuleLineArgs> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant4(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant5<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<PrecDPrecArgs> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant5(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant6<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<(Option<Located<String>>, PatternArgs)> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant6(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant7<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<TerminalSetItem> {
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
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<TerminalSet> {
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
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<PatternArgs> {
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
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<(bool, bool, Option<Location>)> {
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
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> (bool, bool) {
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
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<Option<Location>> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant12(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant13<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<Option<Group>> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant13(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant14<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> IdentOrLiteral {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant14(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant15<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Parsed<AllowTarget> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant15(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant16<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> TokenStream {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant16(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant17<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Box<GrammarArgs> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant17(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant18<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<Parsed<(Option<Located<String>>, PatternArgs)>, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant18(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant19<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<Parsed<PrecDPrecArgs>, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant19(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant20<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Option<Lexed> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant20(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant21<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<Parsed<TerminalSetItem>, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant21(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant22<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<Parsed<PatternArgs>, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant22(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant23<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<Vec<Parsed<PatternArgs>, __RustyLRAllocator>, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant23(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant24<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<Lexed, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant24(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant25<const KEEP: bool>(
        stack: &mut ::rusty_lr_core::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<IdentOrLiteral, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant25(value) = slot else { unreachable!() };
        value
    }
    ///Rule -> ident RuleType colon RuleLines semicolon
    #[inline]
    fn reduce_Rule_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_colon = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut RuleLines = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut RuleType = Self::__take__variant2::<false>(__data_stack);
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<RuleDefArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (mut RuleLines, issues) = RuleLines;
                let value = {
                    let Lexed::Ident(ident) = ident else {
                        unreachable!("Rule-Ident");
                    };
                    if let Some(first) = RuleLines.first_mut() {
                        first.separator_location = Location::from(
                            __rustylr_location_colon,
                        );
                    }
                    RuleDefArgs {
                        name: Located::new(
                            ident.to_string(),
                            Location::from(__rustylr_location_ident),
                        ),
                        typename: RuleType.map(|t| t.stream()),
                        rule_lines: RuleLines,
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::rusty_lr_core::parser::allocation::try_box_in(__res, __rustylr_allocator)?,
        );
        Ok(())
    }
    ///Rule -> ident RuleType colon RuleLines error semicolon
    #[inline]
    fn reduce_Rule_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_colon = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut RuleLines = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut RuleType = Self::__take__variant2::<false>(__data_stack);
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<RuleDefArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (mut RuleLines, mut issues) = RuleLines;
                let value = {
                    let Lexed::Ident(ident) = ident else {
                        unreachable!("Rule-Ident");
                    };
                    issues
                        .push(RecoveredError {
                            message: "Expected semicolon or rule alternative"
                                .to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#production-rules"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    if let Some(first) = RuleLines.first_mut() {
                        first.separator_location = Location::from(
                            __rustylr_location_colon,
                        );
                    }
                    RuleDefArgs {
                        name: Located::new(
                            ident.to_string(),
                            Location::from(__rustylr_location_ident),
                        ),
                        typename: RuleType.map(|t| t.stream()),
                        rule_lines: RuleLines,
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::rusty_lr_core::parser::allocation::try_box_in(__res, __rustylr_allocator)?,
        );
        Ok(())
    }
    ///RuleType -> parengroup
    #[inline]
    fn reduce_RuleType_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut parengroup = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Option<Group>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let Lexed::ParenGroup(parengroup) = parengroup else {
                    unreachable!("RuleType - Group");
                };
                Some(parengroup)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///RuleType ->
    #[inline]
    fn reduce_RuleType_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Option<Group>,
            ::rusty_lr_core::DefaultReduceActionError,
        > { Ok({ None }) })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///RuleLines -> RuleLines pipe RuleLine
    #[inline]
    fn reduce_RuleLines_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_pipe = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut RuleLine = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut RuleLines = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<Vec<RuleLineArgs>>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (mut RuleLines, mut issues) = RuleLines;
                let (mut RuleLine, errors) = RuleLine;
                issues.extend(errors);
                let value = {
                    RuleLine.separator_location = Location::from(
                        __rustylr_location_pipe,
                    );
                    RuleLines.push(RuleLine);
                    RuleLines
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///RuleLines -> RuleLine
    #[inline]
    fn reduce_RuleLines_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut RuleLine = Self::__take__variant4::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<Vec<RuleLineArgs>>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (mut RuleLine, issues) = RuleLine;
                (vec![RuleLine], issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///RuleLine -> MappedSymbol* PrecDef* Action
    #[inline]
    fn reduce_RuleLine_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant13(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant19(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut Action = Self::__take__variant13::<false>(__data_stack);
        let mut PrecDef = Self::__take__variant19::<false>(__data_stack);
        let mut MappedSymbol = Self::__take__variant18::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<RuleLineArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let MappedSymbol = collect_parsed(MappedSymbol, &mut issues);
                let PrecDef = collect_parsed(PrecDef, &mut issues);
                let (Action, errors) = Action;
                issues.extend(errors);
                let value = {
                    RuleLineArgs {
                        tokens: MappedSymbol.into_iter().collect(),
                        reduce_action: Action.map(|action| action.to_token_stream()),
                        separator_location: Location::default(),
                        precs: PrecDef.into_iter().collect(),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant4(
            ::rusty_lr_core::parser::allocation::try_box_in(__res, __rustylr_allocator)?,
        );
        Ok(())
    }
    ///PrecDef -> percent prec IdentOrLiteral
    #[inline]
    fn reduce_PrecDef_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant14(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut IdentOrLiteral = Self::__take__variant14::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PrecDPrecArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > { Ok({ (PrecDPrecArgs::Prec(IdentOrLiteral), Vec::new()) }) })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack
            .push_value(
                Self::__variant5(
                    ::rusty_lr_core::parser::allocation::try_box_in(
                        __res,
                        __rustylr_allocator,
                    )?,
                ),
            )?;
        Ok(())
    }
    ///PrecDef -> percent prec error
    #[inline]
    fn reduce_PrecDef_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PrecDPrecArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Expected <ident> to token or <literal>"
                                .to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    PrecDPrecArgs::None
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack
            .push_value(
                Self::__variant5(
                    ::rusty_lr_core::parser::allocation::try_box_in(
                        __res,
                        __rustylr_allocator,
                    )?,
                ),
            )?;
        Ok(())
    }
    ///PrecDef -> percent dprec int_literal
    #[inline]
    fn reduce_PrecDef_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_int_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut int_literal = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PrecDPrecArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::IntLiteral(i) = int_literal else {
                        unreachable!("PrecDPrecArgs-DPrec");
                    };
                    PrecDPrecArgs::DPrec(
                        Located::new(i, Location::from(__rustylr_location_int_literal)),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack
            .push_value(
                Self::__variant5(
                    ::rusty_lr_core::parser::allocation::try_box_in(
                        __res,
                        __rustylr_allocator,
                    )?,
                ),
            )?;
        Ok(())
    }
    ///PrecDef -> percent dprec error
    #[inline]
    fn reduce_PrecDef_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PrecDPrecArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Expected integer literal".to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#rule-priority"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    PrecDPrecArgs::None
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack
            .push_value(
                Self::__variant5(
                    ::rusty_lr_core::parser::allocation::try_box_in(
                        __res,
                        __rustylr_allocator,
                    )?,
                ),
            )?;
        Ok(())
    }
    ///PrecDef -> percent error
    #[inline]
    fn reduce_PrecDef_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PrecDPrecArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Expected %prec or %dprec".to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#production-rules"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    PrecDPrecArgs::None
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack
            .push_value(
                Self::__variant5(
                    ::rusty_lr_core::parser::allocation::try_box_in(
                        __res,
                        __rustylr_allocator,
                    )?,
                ),
            )?;
        Ok(())
    }
    ///MappedSymbol -> Pattern
    #[inline]
    fn reduce_MappedSymbol_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<(Option<Located<String>>, PatternArgs)>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, issues) = Pattern;
                ((None, Pattern), issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(
            ::rusty_lr_core::parser::allocation::try_box_in(__res, __rustylr_allocator)?,
        );
        Ok(())
    }
    ///MappedSymbol -> ident equal Pattern
    #[inline]
    fn reduce_MappedSymbol_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut Pattern = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<(Option<Located<String>>, PatternArgs)>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, issues) = Pattern;
                let value = {
                    let Lexed::Ident(ident) = ident else {
                        unreachable!("Token-Ident");
                    };
                    (
                        Some(
                            Located::new(
                                ident.to_string(),
                                Location::from(__rustylr_location_ident),
                            ),
                        ),
                        Pattern,
                    )
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(
            ::rusty_lr_core::parser::allocation::try_box_in(__res, __rustylr_allocator)?,
        );
        Ok(())
    }
    ///MappedSymbol -> ident equal error
    #[inline]
    fn reduce_MappedSymbol_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<(Option<Located<String>>, PatternArgs)>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    let Lexed::Ident(ident) = ident else {
                        unreachable!("Token-Ident");
                    };
                    issues
                        .push(RecoveredError {
                            message: "Expected pattern after symbol binding".to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    (
                        Some(
                            Located::new(
                                ident.to_string(),
                                Location::from(__rustylr_location_ident),
                            ),
                        ),
                        PatternArgs::Ident(Default::default()),
                    )
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant6(
            ::rusty_lr_core::parser::allocation::try_box_in(__res, __rustylr_allocator)?,
        );
        Ok(())
    }
    ///TerminalSetItem -> ident
    #[inline]
    fn reduce_TerminalSetItem_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_ident = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSetItem>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::Ident(ident) = ident else {
                        unreachable!("TerminalSetItem-Range1");
                    };
                    TerminalSetItem::Terminal(
                        Located::new(
                            ident.to_string(),
                            Location::from(__rustylr_location_ident),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant7(__res);
        Ok(())
    }
    ///TerminalSetItem -> ident minus ident
    #[inline]
    fn reduce_TerminalSetItem_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSetItem>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::Ident(first) = first else {
                        unreachable!("TerminalSetItem-Range1");
                    };
                    let Lexed::Ident(last) = last else {
                        unreachable!("TerminalSetItem-Range3");
                    };
                    TerminalSetItem::Range(
                        Located::new(
                            first.to_string(),
                            Location::from(__rustylr_location_first),
                        ),
                        Located::new(
                            last.to_string(),
                            Location::from(__rustylr_location_last),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant7(__res);
        Ok(())
    }
    ///TerminalSetItem -> ident minus error
    #[inline]
    fn reduce_TerminalSetItem_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSetItem>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Expected ident for terminal set".to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    TerminalSetItem::Terminal(Default::default())
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant7(__res))?;
        Ok(())
    }
    ///TerminalSetItem -> char_literal
    #[inline]
    fn reduce_TerminalSetItem_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_char_literal = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut char_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSetItem>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::CharLiteral(ch) = char_literal else {
                        unreachable!("TerminalSetItem-CharLiteral1");
                    };
                    TerminalSetItem::Char(
                        Located::new(
                            ch.value(),
                            Location::from(__rustylr_location_char_literal),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant7(__res);
        Ok(())
    }
    ///TerminalSetItem -> char_literal minus char_literal
    #[inline]
    fn reduce_TerminalSetItem_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSetItem>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::CharLiteral(first) = first else {
                        unreachable!("TerminalSetItem-CharLiteral2");
                    };
                    let Lexed::CharLiteral(last) = last else {
                        unreachable!("TerminalSetItem-CharLiteral3");
                    };
                    TerminalSetItem::CharRange(
                        Located::new(
                            first.value(),
                            Location::from(__rustylr_location_first),
                        ),
                        Located::new(
                            last.value(),
                            Location::from(__rustylr_location_last),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant7(__res);
        Ok(())
    }
    ///TerminalSetItem -> char_literal minus error
    #[inline]
    fn reduce_TerminalSetItem_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSetItem>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Expected char literal for terminal set"
                                .to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    TerminalSetItem::Terminal(Default::default())
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant7(__res))?;
        Ok(())
    }
    ///TerminalSetItem -> byte_literal
    #[inline]
    fn reduce_TerminalSetItem_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_byte_literal = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut byte_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSetItem>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::ByteLiteral(b) = byte_literal else {
                        unreachable!("TerminalSetItem-ByteLiteral1");
                    };
                    TerminalSetItem::Byte(
                        Located::new(
                            b.value(),
                            Location::from(__rustylr_location_byte_literal),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant7(__res);
        Ok(())
    }
    ///TerminalSetItem -> byte_literal minus byte_literal
    #[inline]
    fn reduce_TerminalSetItem_7(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSetItem>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::ByteLiteral(first) = first else {
                        unreachable!("TerminalSetItem-ByteLiteral2");
                    };
                    let Lexed::ByteLiteral(last) = last else {
                        unreachable!("TerminalSetItem-ByteLiteral3");
                    };
                    TerminalSetItem::ByteRange(
                        Located::new(
                            first.value(),
                            Location::from(__rustylr_location_first),
                        ),
                        Located::new(
                            last.value(),
                            Location::from(__rustylr_location_last),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant7(__res);
        Ok(())
    }
    ///TerminalSetItem -> byte_literal minus error
    #[inline]
    fn reduce_TerminalSetItem_8(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSetItem>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Expected byte literal for terminal set"
                                .to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    TerminalSetItem::Terminal(Default::default())
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant7(__res))?;
        Ok(())
    }
    ///TerminalSet -> lbracket caret? TerminalSetItem* rbracket
    #[inline]
    fn reduce_TerminalSet_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant21(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_rbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_lbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut TerminalSetItem = Self::__take__variant21::<false>(__data_stack);
        let mut caret = Self::__take__variant20::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSet>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let TerminalSetItem = collect_parsed(TerminalSetItem, &mut issues);
                let value = {
                    TerminalSet {
                        negate: caret.is_some(),
                        items: TerminalSetItem.into_iter().collect(),
                        open_location: Location::from(__rustylr_location_lbracket),
                        close_location: Location::from(__rustylr_location_rbracket),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant8(__res))?;
        Ok(())
    }
    ///TerminalSet -> lbracket caret? error rbracket
    #[inline]
    fn reduce_TerminalSet_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_rbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_lbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut caret = Self::__take__variant20::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSet>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Expected terminal set item".to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    TerminalSet {
                        negate: caret.is_some(),
                        items: vec![],
                        open_location: Location::from(__rustylr_location_lbracket),
                        close_location: Location::from(__rustylr_location_rbracket),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant8(__res))?;
        Ok(())
    }
    ///TerminalSet -> dot
    #[inline]
    fn reduce_TerminalSet_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_dot = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<TerminalSet>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let span = Location::from(__rustylr_location_dot);
                    TerminalSet {
                        negate: true,
                        items: vec![],
                        open_location: span.clone(),
                        close_location: span,
                    }
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant8(__res))?;
        Ok(())
    }
    ///Pattern -> ident
    #[inline]
    fn reduce_Pattern_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_ident = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::Ident(ident) = ident else {
                        unreachable!("Pattern-Ident");
                    };
                    PatternArgs::Ident(
                        Located::new(
                            ident.to_string(),
                            Location::from(__rustylr_location_ident),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> Pattern bounds
    #[inline]
    fn reduce_Pattern_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_bounds = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut bounds = Self::__take__terminals::<false>(__data_stack);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, mut issues) = Pattern;
                let value = {
                    let Lexed::Bounds(_, counts) = bounds else { unreachable!() };
                    Pattern
                        .counted(
                            counts,
                            false,
                            Location::from(__rustylr_location_bounds),
                            &mut issues,
                        )
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> Pattern bounds question
    #[inline]
    fn reduce_Pattern_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_bounds = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut bounds = Self::__take__terminals::<false>(__data_stack);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, mut issues) = Pattern;
                let value = {
                    let Lexed::Bounds(_, counts) = bounds else { unreachable!() };
                    Pattern
                        .counted(
                            counts,
                            true,
                            Location::from(__rustylr_location_bounds)
                                .merge(&Location::from(__rustylr_location_question)),
                            &mut issues,
                        )
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> Pattern plus
    #[inline]
    fn reduce_Pattern_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_plus = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut plus = Self::__take__terminals::<false>(__data_stack);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, issues) = Pattern;
                let value = {
                    let Lexed::Plus(plus) = plus else {
                        unreachable!("Pattern-Plus");
                    };
                    PatternArgs::Plus {
                        base: Box::new(Pattern),
                        lazy: false,
                        op_location: Location::from(__rustylr_location_plus),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> Pattern plus question
    #[inline]
    fn reduce_Pattern_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_plus = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, issues) = Pattern;
                let value = {
                    PatternArgs::Plus {
                        base: Box::new(Pattern),
                        lazy: true,
                        op_location: Location::from(__rustylr_location_plus)
                            .merge(&Location::from(__rustylr_location_question)),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> Pattern star
    #[inline]
    fn reduce_Pattern_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_star = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, issues) = Pattern;
                let value = {
                    PatternArgs::Star {
                        base: Box::new(Pattern),
                        lazy: false,
                        op_location: Location::from(__rustylr_location_star),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> Pattern star question
    #[inline]
    fn reduce_Pattern_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_star = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, issues) = Pattern;
                let value = {
                    PatternArgs::Star {
                        base: Box::new(Pattern),
                        lazy: true,
                        op_location: Location::from(__rustylr_location_star)
                            .merge(&Location::from(__rustylr_location_question)),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> Pattern question
    #[inline]
    fn reduce_Pattern_7(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, issues) = Pattern;
                let value = {
                    PatternArgs::Question {
                        base: Box::new(Pattern),
                        lazy: false,
                        op_location: Location::from(__rustylr_location_question),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> Pattern question question
    #[inline]
    fn reduce_Pattern_8(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_q2 = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_q1 = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, issues) = Pattern;
                let value = {
                    PatternArgs::Question {
                        base: Box::new(Pattern),
                        lazy: true,
                        op_location: Location::from(__rustylr_location_q1)
                            .merge(&Location::from(__rustylr_location_q2)),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> Pattern exclamation
    #[inline]
    fn reduce_Pattern_9(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_exclamation = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Pattern, issues) = Pattern;
                let value = {
                    PatternArgs::Exclamation {
                        base: Box::new(Pattern),
                        op_location: Location::from(__rustylr_location_exclamation),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> TerminalSet
    #[inline]
    fn reduce_Pattern_10(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant8(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut TerminalSet = Self::__take__variant8::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (TerminalSet, issues) = TerminalSet;
                (PatternArgs::TerminalSet(TerminalSet), issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> lparen $sep(Pattern*, pipe, +) rparen
    #[inline]
    fn reduce_Pattern_11(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant23(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_rparen = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_lparen = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut Pattern = Self::__take__variant23::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let Pattern = Pattern
                    .into_iter()
                    .map(|items| collect_parsed(items, &mut issues))
                    .collect::<Vec<_>>();
                let value = {
                    PatternArgs::Group {
                        alternatives: Pattern
                            .into_iter()
                            .map(|items| items.into_iter().collect())
                            .collect(),
                        open_location: Location::from(__rustylr_location_lparen),
                        close_location: Location::from(__rustylr_location_rparen),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant9(__res))?;
        Ok(())
    }
    ///Pattern -> lparen error rparen
    #[inline]
    fn reduce_Pattern_12(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "syntax error when parsing GROUP".to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    PatternArgs::Ident(Default::default())
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant9(__res))?;
        Ok(())
    }
    ///Pattern -> byte_literal
    #[inline]
    fn reduce_Pattern_13(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_byte_literal = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut byte_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::ByteLiteral(b) = byte_literal else {
                        unreachable!("Pattern-ByteLiteral");
                    };
                    PatternArgs::Byte(
                        Located::new(
                            b.value(),
                            Location::from(__rustylr_location_byte_literal),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> byte_str_literal
    #[inline]
    fn reduce_Pattern_14(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_byte_str_literal = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut byte_str_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::ByteStrLiteral(b) = byte_str_literal else {
                        unreachable!("Pattern-ByteStringLiteral");
                    };
                    PatternArgs::ByteString(
                        Located::new(
                            b.value(),
                            Location::from(__rustylr_location_byte_str_literal),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> char_literal
    #[inline]
    fn reduce_Pattern_15(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_char_literal = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut char_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::CharLiteral(c) = char_literal else {
                        unreachable!("Pattern-CharLiteral");
                    };
                    PatternArgs::Char(
                        Located::new(
                            c.value(),
                            Location::from(__rustylr_location_char_literal),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> str_literal
    #[inline]
    fn reduce_Pattern_16(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_str_literal = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut str_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::StrLiteral(s) = str_literal else {
                        unreachable!("Pattern-StringLiteral");
                    };
                    PatternArgs::String(
                        Located::new(
                            s.value(),
                            Location::from(__rustylr_location_str_literal),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> Pattern minus Pattern
    #[inline]
    fn reduce_Pattern_17(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut p2 = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut p1 = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (p1, mut issues) = p1;
                let (p2, errors) = p2;
                issues.extend(errors);
                (
                    PatternArgs::Minus {
                        base: Box::new(p1),
                        exclude: Box::new(p2),
                    },
                    issues,
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> dollar ident lparen Pattern comma Pattern SepOptions rparen
    #[inline]
    fn reduce_Pattern_18(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant10(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 6);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut SepOptions = Self::__take__variant10::<false>(__data_stack);
        let mut del = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut base = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<PatternArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (base, mut issues) = base;
                let (del, errors) = del;
                issues.extend(errors);
                let (SepOptions, errors) = SepOptions;
                issues.extend(errors);
                let value = {
                    let Lexed::Ident(ident) = ident else {
                        unreachable!("Pattern-Sep-Ident");
                    };
                    if ident != "sep" {
                        issues
                            .push(RecoveredError {
                                message: "Expected $sep".to_string(),
                                link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                                    .to_string(),
                                location: Location::from(__rustylr_location_ident),
                            });
                    }
                    let (at_least_one, lazy, trailing) = SepOptions;
                    PatternArgs::Sep {
                        base: Box::new(base),
                        delimiter: Box::new(del),
                        at_least_one,
                        lazy,
                        trailing,
                        location: Location::from(__rustylr_location0.clone()),
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant9(__res))?;
        Ok(())
    }
    ///SepOptions -> comma?
    #[inline]
    fn reduce_SepOptions_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<(bool, bool, Option<Location>)>,
            ::rusty_lr_core::DefaultReduceActionError,
        > { Ok({ ((false, false, None), Vec::new()) }) })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant10(__res);
        Ok(())
    }
    ///SepOptions -> comma SepTrailing
    #[inline]
    fn reduce_SepOptions_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant12(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut SepTrailing = Self::__take__variant12::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<(bool, bool, Option<Location>)>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (SepTrailing, issues) = SepTrailing;
                ((false, false, SepTrailing), issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant10(__res))?;
        Ok(())
    }
    ///SepOptions -> comma SepQuantifier
    #[inline]
    fn reduce_SepOptions_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant11(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut SepQuantifier = Self::__take__variant11::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<(bool, bool, Option<Location>)>,
            ::rusty_lr_core::DefaultReduceActionError,
        > { Ok({ ((SepQuantifier.0, SepQuantifier.1, None), Vec::new()) }) })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant10(__res))?;
        Ok(())
    }
    ///SepOptions -> comma SepQuantifier comma SepTrailing
    #[inline]
    fn reduce_SepOptions_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant12(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant11(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        let mut SepTrailing = Self::__take__variant12::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut SepQuantifier = Self::__take__variant11::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<(bool, bool, Option<Location>)>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (SepTrailing, issues) = SepTrailing;
                ((SepQuantifier.0, SepQuantifier.1, SepTrailing), issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant10(__res))?;
        Ok(())
    }
    ///SepOptions -> error
    #[inline]
    fn reduce_SepOptions_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<(bool, bool, Option<Location>)>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Unexpected $sep arguments".to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#repetition-and-lists"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    (false, false, None)
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant10(__res);
        Ok(())
    }
    ///SepOptions -> comma error
    #[inline]
    fn reduce_SepOptions_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<(bool, bool, Option<Location>)>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Expected '+', '+?', '*', '*?', or 'trailing'"
                                .to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#repetition-and-lists"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    (false, false, None)
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant10(__res))?;
        Ok(())
    }
    ///SepOptions -> comma SepQuantifier comma error
    #[inline]
    fn reduce_SepOptions_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant11(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut SepQuantifier = Self::__take__variant11::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<(bool, bool, Option<Location>)>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Expected 'trailing' after the $sep quantifier"
                                .to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#repetition-and-lists"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    (SepQuantifier.0, SepQuantifier.1, None)
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant10(__res))?;
        Ok(())
    }
    ///SepQuantifier -> plus question?
    #[inline]
    fn reduce_SepQuantifier_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut question = Self::__take__variant20::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            (bool, bool),
            ::rusty_lr_core::DefaultReduceActionError,
        > { Ok({ (true, question.is_some()) }) })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant11(__res))?;
        Ok(())
    }
    ///SepQuantifier -> star question?
    #[inline]
    fn reduce_SepQuantifier_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut question = Self::__take__variant20::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            (bool, bool),
            ::rusty_lr_core::DefaultReduceActionError,
        > { Ok({ (false, question.is_some()) }) })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant11(__res))?;
        Ok(())
    }
    ///SepTrailing -> ident
    #[inline]
    fn reduce_SepTrailing_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_ident = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<Option<Location>>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    let Lexed::Ident(ident) = ident else { unreachable!("SepTrailing") };
                    if ident == "trailing" {
                        Some(Location::from(__rustylr_location_ident))
                    } else {
                        issues
                            .push(RecoveredError {
                                message: "Expected 'trailing' in $sep".to_string(),
                                link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#repetition-and-lists"
                                    .to_string(),
                                location: Location::from(__rustylr_location_ident),
                            });
                        None
                    }
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant12(__res);
        Ok(())
    }
    ///Action -> bracegroup
    #[inline]
    fn reduce_Action_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut bracegroup = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<Option<Group>>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::BraceGroup(bracegroup) = bracegroup else {
                        unreachable!("Action0");
                    };
                    Some(bracegroup)
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant13(__res);
        Ok(())
    }
    ///Action -> error
    #[inline]
    fn reduce_Action_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<Option<Group>>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut issues = Vec::new();
                let value = {
                    issues
                        .push(RecoveredError {
                            message: "Expected reduce action block or rule terminator"
                                .to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#reduceaction-optional"
                                .to_string(),
                            location: Location::from(__rustylr_location_error),
                        });
                    None
                };
                (value, issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant13(__res);
        Ok(())
    }
    ///Action ->
    #[inline]
    fn reduce_Action_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<Option<Group>>,
            ::rusty_lr_core::DefaultReduceActionError,
        > { Ok({ (None, Vec::new()) }) })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant13(__res))?;
        Ok(())
    }
    ///IdentOrLiteral -> ident
    #[inline]
    fn reduce_IdentOrLiteral_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_ident = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            IdentOrLiteral,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("IdentOrLiteral-Ident");
                };
                IdentOrLiteral::Ident(
                    Located::new(
                        ident.to_string(),
                        Location::from(__rustylr_location_ident),
                    ),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant14(__res);
        Ok(())
    }
    ///IdentOrLiteral -> byte_literal
    #[inline]
    fn reduce_IdentOrLiteral_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_byte_literal = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut byte_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            IdentOrLiteral,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let Lexed::ByteLiteral(b) = byte_literal else {
                    unreachable!("IdentOrLiteral-ByteLiteral");
                };
                IdentOrLiteral::Byte(
                    Located::new(
                        b.value(),
                        Location::from(__rustylr_location_byte_literal),
                    ),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant14(__res);
        Ok(())
    }
    ///IdentOrLiteral -> char_literal
    #[inline]
    fn reduce_IdentOrLiteral_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_char_literal = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut char_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            IdentOrLiteral,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let Lexed::CharLiteral(c) = char_literal else {
                    unreachable!("IdentOrLiteral-CharLiteral");
                };
                IdentOrLiteral::Char(
                    Located::new(
                        c.value(),
                        Location::from(__rustylr_location_char_literal),
                    ),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant14(__res);
        Ok(())
    }
    ///AllowTarget -> ident
    #[inline]
    fn reduce_AllowTarget_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_ident = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<AllowTarget>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::Ident(ident) = ident else {
                        unreachable!("AllowTarget-Ident");
                    };
                    AllowTarget::Ident(
                        Located::new(
                            ident.to_string(),
                            Location::from(__rustylr_location_ident),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant15(__res);
        Ok(())
    }
    ///AllowTarget -> dollar
    #[inline]
    fn reduce_AllowTarget_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_dollar = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<AllowTarget>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                (
                    AllowTarget::Ident(
                        Located::new(
                            "$".to_string(),
                            Location::from(__rustylr_location_dollar),
                        ),
                    ),
                    Vec::new(),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant15(__res))?;
        Ok(())
    }
    ///AllowTarget -> byte_literal
    #[inline]
    fn reduce_AllowTarget_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_byte_literal = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut byte_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<AllowTarget>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::ByteLiteral(b) = byte_literal else {
                        unreachable!("AllowTarget-ByteLiteral");
                    };
                    AllowTarget::Byte(
                        Located::new(
                            b.value(),
                            Location::from(__rustylr_location_byte_literal),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant15(__res);
        Ok(())
    }
    ///AllowTarget -> char_literal
    #[inline]
    fn reduce_AllowTarget_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_char_literal = ::core::clone::Clone::clone(
            __rustylr_location0,
        );
        let mut char_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<AllowTarget>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::CharLiteral(c) = char_literal else {
                        unreachable!("AllowTarget-CharLiteral");
                    };
                    AllowTarget::Char(
                        Located::new(
                            c.value(),
                            Location::from(__rustylr_location_char_literal),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant15(__res);
        Ok(())
    }
    ///AllowTarget -> char_literal minus char_literal
    #[inline]
    fn reduce_AllowTarget_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<AllowTarget>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::CharLiteral(first) = first else {
                        unreachable!("AllowTarget-CharLiteralRange1");
                    };
                    let Lexed::CharLiteral(last) = last else {
                        unreachable!("AllowTarget-CharLiteralRange2");
                    };
                    AllowTarget::CharRange(
                        Located::new(
                            first.value(),
                            Location::from(__rustylr_location_first),
                        ),
                        Located::new(
                            last.value(),
                            Location::from(__rustylr_location_last),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant15(__res);
        Ok(())
    }
    ///AllowTarget -> byte_literal minus byte_literal
    #[inline]
    fn reduce_AllowTarget_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<AllowTarget>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let value = {
                    let Lexed::ByteLiteral(first) = first else {
                        unreachable!("AllowTarget-ByteLiteralRange1");
                    };
                    let Lexed::ByteLiteral(last) = last else {
                        unreachable!("AllowTarget-ByteLiteralRange2");
                    };
                    AllowTarget::ByteRange(
                        Located::new(
                            first.value(),
                            Location::from(__rustylr_location_first),
                        ),
                        Located::new(
                            last.value(),
                            Location::from(__rustylr_location_last),
                        ),
                    )
                };
                (value, Vec::new())
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant15(__res);
        Ok(())
    }
    ///AllowTarget -> TerminalSet
    #[inline]
    fn reduce_AllowTarget_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant8(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut TerminalSet = Self::__take__variant8::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Parsed<AllowTarget>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (TerminalSet, issues) = TerminalSet;
                (AllowTarget::TerminalSet(TerminalSet), issues)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant15(__res);
        Ok(())
    }
    ///RustCode -> [^semicolon]+
    #[inline]
    fn reduce_RustCode_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant24(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut t = Self::__take__variant24::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            TokenStream,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let mut tokens = TokenStream::new();
                for token in t.into_iter() {
                    token.append_to_stream(&mut tokens);
                }
                tokens
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant16(__res);
        Ok(())
    }
    ///Prefix ->
    #[inline]
    fn reduce_Prefix_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > { Ok({ Box::default() }) })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant17(__res))?;
        Ok(())
    }
    ///Grammar -> Prefix Rule
    #[inline]
    fn reduce_Grammar_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut Rule = Self::__take__variant1::<false>(__data_stack);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Rule, errors) = Rule;
                acc.error_recovered.extend(errors);
                acc.rules.push(Rule);
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent token ident RustCode semicolon
    #[inline]
    fn reduce_Grammar_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut RustCode = Self::__take__variant16::<false>(__data_stack);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("TokenDef-Ident");
                };
                acc.terminals
                    .push((
                        Located::new(
                            ident.to_string(),
                            Location::from(__rustylr_location_ident),
                        ),
                        RustCode,
                    ));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent token ident semicolon
    #[inline]
    fn reduce_Grammar_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected token definition".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#token-definition-must-defined"
                            .to_string(),
                        location: Location::from(__rustylr_location_ident),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent token error semicolon
    #[inline]
    fn reduce_Grammar_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected token name".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#token-definition-must-defined"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent merge ident Action semicolon
    #[inline]
    fn reduce_Grammar_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant13(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut Action = Self::__take__variant13::<false>(__data_stack);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (Action, errors) = Action;
                acc.error_recovered.extend(errors);
                let Lexed::Ident(ident) = ident else { unreachable!() };
                acc.merges
                    .push((
                        Located::new(
                            ident.to_string(),
                            Location::from(__rustylr_location_ident),
                        ),
                        Action.map(|group| group.into_token_stream()),
                    ));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent merge error semicolon
    #[inline]
    fn reduce_Grammar_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected a nonterminal after %merge".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#merge"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent start ident semicolon
    #[inline]
    fn reduce_Grammar_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("StartDef-Ident");
                };
                acc.start_rule_name
                    .push(
                        Located::new(
                            ident.to_string(),
                            Location::from(__rustylr_location_ident),
                        ),
                    );
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent start error semicolon
    #[inline]
    fn reduce_Grammar_7(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected start rule name".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#start-symbol-must-defined"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent tokentype RustCode semicolon
    #[inline]
    fn reduce_Grammar_8(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_tokentype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut RustCode = Self::__take__variant16::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.token_typename
                    .push((Location::from(__rustylr_location_tokentype), RustCode));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent tokentype semicolon
    #[inline]
    fn reduce_Grammar_9(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_tokentype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected token type definition".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#token-type-must-defined"
                            .to_string(),
                        location: Location::from(__rustylr_location_tokentype),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent left IdentOrLiteral+ semicolon
    #[inline]
    fn reduce_Grammar_10(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant25(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_left = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut IdentOrLiteral = Self::__take__variant25::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.precedences
                    .push((
                        Location::from(__rustylr_location_left),
                        Some(Associativity::Left),
                        IdentOrLiteral.into_iter().collect(),
                    ));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent left error semicolon
    #[inline]
    fn reduce_Grammar_11(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected <ident> to token or <literal>".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent right IdentOrLiteral+ semicolon
    #[inline]
    fn reduce_Grammar_12(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant25(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_right = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut IdentOrLiteral = Self::__take__variant25::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.precedences
                    .push((
                        Location::from(__rustylr_location_right),
                        Some(Associativity::Right),
                        IdentOrLiteral.into_iter().collect(),
                    ));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent right error semicolon
    #[inline]
    fn reduce_Grammar_13(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected <ident> to token or <literal>".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent precedence IdentOrLiteral+ semicolon
    #[inline]
    fn reduce_Grammar_14(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant25(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_precedence = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut IdentOrLiteral = Self::__take__variant25::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.precedences
                    .push((
                        Location::from(__rustylr_location_precedence),
                        None,
                        IdentOrLiteral.into_iter().collect(),
                    ));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent precedence error semicolon
    #[inline]
    fn reduce_Grammar_15(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected <ident> to token or <literal>".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent errortype RustCode semicolon
    #[inline]
    fn reduce_Grammar_16(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_errortype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut RustCode = Self::__take__variant16::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_typename
                    .push((Location::from(__rustylr_location_errortype), RustCode));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent errortype semicolon
    #[inline]
    fn reduce_Grammar_17(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_errortype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected error type definition".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#error-type-optional"
                            .to_string(),
                        location: Location::from(__rustylr_location_errortype),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent moduleprefix RustCode semicolon
    #[inline]
    fn reduce_Grammar_18(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_moduleprefix = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut RustCode = Self::__take__variant16::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.module_prefix
                    .push((Location::from(__rustylr_location_moduleprefix), RustCode));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent moduleprefix semicolon
    #[inline]
    fn reduce_Grammar_19(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_moduleprefix = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected moduleprefix definition".to_string(),
                        link: "This is hidden directive, user must not use this explicitly"
                            .to_string(),
                        location: Location::from(__rustylr_location_moduleprefix),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent lalr semicolon
    #[inline]
    fn reduce_Grammar_20(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_lalr = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.warnings
                    .push(crate::error::Warning::DeprecatedDirective {
                        location: Location::from(__rustylr_location_lalr),
                        message: "`%lalr;` is no longer supported and is ignored. The optimizer automatically applies verified state merges where possible.",
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent lalr error semicolon
    #[inline]
    fn reduce_Grammar_21(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected semicolon".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#optimization-levels"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent optimize ident semicolon
    #[inline]
    fn reduce_Grammar_22(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("OptimizeDef-Ident")
                };
                match ident.to_string().parse() {
                    Ok(level) => acc.optimization = level,
                    Err(_) => {
                        acc.error_recovered
                            .push(RecoveredError {
                                message: "Expected none, balanced, speed or size after %optimize"
                                    .to_string(),
                                link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#optimization-levels"
                                    .to_string(),
                                location: Location::from(__rustylr_location_ident),
                            })
                    }
                }
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent optimize error semicolon
    #[inline]
    fn reduce_Grammar_23(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected none, balanced, speed or size after %optimize"
                            .to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#optimization-levels"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent location RustCode semicolon
    #[inline]
    fn reduce_Grammar_24(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_location = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut RustCode = Self::__take__variant16::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.location_typename
                    .push((Location::from(__rustylr_location_location), RustCode));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent location semicolon
    #[inline]
    fn reduce_Grammar_25(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_location = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected location type definition".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#location-tracking"
                            .to_string(),
                        location: Location::from(__rustylr_location_location),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent deny ident semicolon
    #[inline]
    fn reduce_Grammar_26(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let Lexed::Ident(ident) = ident else { unreachable!("DenyDef-Ident") };
                match ident.to_string().as_str() {
                    "conflicts" => acc.deny_conflicts = true,
                    "ambiguity" => acc.deny_ambiguity = true,
                    _ => {
                        acc.error_recovered
                            .push(RecoveredError {
                                message: "Expected conflicts or ambiguity after %deny"
                                    .to_string(),
                                link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                                    .to_string(),
                                location: Location::from(__rustylr_location_ident),
                            })
                    }
                }
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent deny error semicolon
    #[inline]
    fn reduce_Grammar_27(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected conflicts or ambiguity after %deny"
                            .to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent allow ident semicolon
    #[inline]
    fn reduce_Grammar_28(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("AllowDef-Ident");
                };
                acc.allowed_diagnostics
                    .push((
                        Located::new(
                            ident.to_string(),
                            Location::from(__rustylr_location_ident),
                        ),
                        None,
                    ));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent allow ident lparen AllowTarget rparen semicolon
    #[inline]
    fn reduce_Grammar_29(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant15(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut AllowTarget = Self::__take__variant15::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let (AllowTarget, errors) = AllowTarget;
                acc.error_recovered.extend(errors);
                let Lexed::Ident(ident) = ident else {
                    unreachable!("AllowDef-Ident");
                };
                acc.allowed_diagnostics
                    .push((
                        Located::new(
                            ident.to_string(),
                            Location::from(__rustylr_location_ident),
                        ),
                        Some(AllowTarget),
                    ));
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent allow ident lparen error rparen semicolon
    #[inline]
    fn reduce_Grammar_30(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 5);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 7);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected diagnostic suppression target".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent allow error semicolon
    #[inline]
    fn reduce_Grammar_31(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 4);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected diagnostic name".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent ident semicolon
    #[inline]
    fn reduce_Grammar_32(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("unknown directive")
                };
                let (message, section) = if ident == "nooptim" {
                    (
                        "Replace %nooptim; with %optimize none;".to_string(),
                        "optimization-levels",
                    )
                } else {
                    (format!("Unknown directive %{}", ident), "syntax")
                };
                acc.error_recovered
                    .push(RecoveredError {
                        message,
                        link: format!(
                            "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#{}",
                            section
                        ),
                        location: Location::from(__rustylr_location_ident),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///Grammar -> Prefix percent error semicolon
    #[inline]
    fn reduce_Grammar_33(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr_core::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 3);
        let mut acc = Self::__take__variant17::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<
            Box<GrammarArgs>,
            ::rusty_lr_core::DefaultReduceActionError,
        > {
            Ok({
                acc.error_recovered
                    .push(RecoveredError {
                        message: "Expected directive, e.g. %token, %start, ..."
                            .to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#syntax"
                            .to_string(),
                        location: Location::from(__rustylr_location_error),
                    });
                acc
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///MappedSymbol+ -> MappedSymbol
    #[inline]
    fn reduce__MappedSymbolPlusInner18_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant18(__res);
        Ok(())
    }
    ///MappedSymbol+ -> MappedSymbol+ MappedSymbol
    #[inline]
    fn reduce__MappedSymbolPlusInner18_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__variant6::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant18(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///MappedSymbol* ->
    #[inline]
    fn reduce__MappedSymbolStar19_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr_core::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant18(__res))?;
        Ok(())
    }
    ///PrecDef+ -> PrecDef
    #[inline]
    fn reduce__PrecDefPlusInner20_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant5(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant19(__res);
        Ok(())
    }
    ///PrecDef+ -> PrecDef+ PrecDef
    #[inline]
    fn reduce__PrecDefPlusInner20_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant19(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__variant5::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant19(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///PrecDef* ->
    #[inline]
    fn reduce__PrecDefStar21_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr_core::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant19(__res))?;
        Ok(())
    }
    ///caret? -> caret
    #[inline]
    fn reduce__caretQuestion22_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant20(__res);
        Ok(())
    }
    ///caret? ->
    #[inline]
    fn reduce__caretQuestion22_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant20(__res))?;
        Ok(())
    }
    ///TerminalSetItem+ -> TerminalSetItem
    #[inline]
    fn reduce__TerminalSetItemPlusInner23_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant7(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant21(__res);
        Ok(())
    }
    ///TerminalSetItem+ -> TerminalSetItem+ TerminalSetItem
    #[inline]
    fn reduce__TerminalSetItemPlusInner23_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant21(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__variant7::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant21(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///TerminalSetItem* ->
    #[inline]
    fn reduce__TerminalSetItemStar24_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr_core::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant21(__res))?;
        Ok(())
    }
    ///Pattern+ -> Pattern
    #[inline]
    fn reduce__PatternPlusInner25_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant22(__res);
        Ok(())
    }
    ///Pattern+ -> Pattern+ Pattern
    #[inline]
    fn reduce__PatternPlusInner25_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant22(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__variant9::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant22(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Pattern* ->
    #[inline]
    fn reduce__PatternStar26_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr_core::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant22(__res))?;
        Ok(())
    }
    ///$sep(Pattern*, pipe, +) -> Pattern*
    #[inline]
    fn reduce___PatternStar26SepPlusInner27_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant22(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __token0 = Self::__take__variant22::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant23(__res);
        Ok(())
    }
    ///$sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +) pipe Pattern*
    #[inline]
    fn reduce___PatternStar26SepPlusInner27_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant22(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant23(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant22::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant23(__rustylr_items) => __rustylr_items.push_value(__token1)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///question? ->
    #[inline]
    fn reduce__questionQuestion30_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant20(__res))?;
        Ok(())
    }
    ///[^semicolon]+ -> [^semicolon]
    #[inline]
    fn reduce___TermSet31PlusInner32_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant24(__res);
        Ok(())
    }
    ///[^semicolon]+ -> [^semicolon]+ [^semicolon]
    #[inline]
    fn reduce___TermSet31PlusInner32_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant24(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__terminals::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant24(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///IdentOrLiteral+ -> IdentOrLiteral
    #[inline]
    fn reduce__IdentOrLiteralPlusInner34_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant14(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant14::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant25(__res);
        Ok(())
    }
    ///IdentOrLiteral+ -> IdentOrLiteral+ IdentOrLiteral
    #[inline]
    fn reduce__IdentOrLiteralPlusInner34_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant14(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant25(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__variant14::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant25(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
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
impl<
    __RustyLRAllocator: ::rusty_lr_core::__prelude::Allocator + Copy,
> ::rusty_lr_core::parser::semantic_value::SemanticValue for __Data<__RustyLRAllocator> {
    type Allocator = __RustyLRAllocator;
    #[inline]
    fn copy_branch(
        &self,
        _: fn(&Self) -> Self,
    ) -> ::rusty_lr_core::parser::allocation::AllocResult<Self> {
        #[allow(unused_imports)]
        use ::rusty_lr_core::parser::allocation::Ordinary as _;
        Ok(
            match self {
                Self::__terminals(__value) => {
                    Self::__terminals(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant1(__value) => {
                    Self::__variant1(
                        ::rusty_lr_core::parser::allocation::copy_box(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant2(__value) => {
                    Self::__variant2(
                        match __value {
                            Some(__item) => {
                                Some(
                                    (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                        .copy_value()?,
                                )
                            }
                            None => None,
                        },
                    )
                }
                Self::__variant3(__value) => {
                    Self::__variant3(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant4(__value) => {
                    Self::__variant4(
                        ::rusty_lr_core::parser::allocation::copy_box(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant5(__value) => {
                    Self::__variant5(
                        ::rusty_lr_core::parser::allocation::copy_box(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant6(__value) => {
                    Self::__variant6(
                        ::rusty_lr_core::parser::allocation::copy_box(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant7(__value) => {
                    Self::__variant7(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant8(__value) => {
                    Self::__variant8(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant9(__value) => {
                    Self::__variant9(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant10(__value) => {
                    Self::__variant10(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant11(__value) => {
                    Self::__variant11((
                        (&::rusty_lr_core::parser::allocation::Leaf(&(__value).0))
                            .copy_value()?,
                        (&::rusty_lr_core::parser::allocation::Leaf(&(__value).1))
                            .copy_value()?,
                    ))
                }
                Self::__variant12(__value) => {
                    Self::__variant12(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant13(__value) => {
                    Self::__variant13(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant14(__value) => {
                    Self::__variant14(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant15(__value) => {
                    Self::__variant15(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant16(__value) => {
                    Self::__variant16(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant17(__value) => {
                    Self::__variant17(
                        ::rusty_lr_core::parser::allocation::copy_box(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant18(__value) => {
                    Self::__variant18(
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant19(__value) => {
                    Self::__variant19(
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant20(__value) => {
                    Self::__variant20(
                        match __value {
                            Some(__item) => {
                                Some(
                                    (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                        .copy_value()?,
                                )
                            }
                            None => None,
                        },
                    )
                }
                Self::__variant21(__value) => {
                    Self::__variant21(
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant22(__value) => {
                    Self::__variant22(
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant23(__value) => {
                    Self::__variant23(
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                ::rusty_lr_core::parser::allocation::copy_list(
                                    __item,
                                    |__item| Ok(
                                        (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                            .copy_value()?,
                                    ),
                                )?,
                            ),
                        )?,
                    )
                }
                Self::__variant24(__value) => {
                    Self::__variant24(
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant25(__value) => {
                    Self::__variant25(
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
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
    type Term = Lexed;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr_core::DefaultReduceActionError;
    type Location = std::ops::Range<usize>;
    const ELIDE_NOOP_LOCATION_STACK: bool = <std::ops::Range<
        usize,
    > as ::rusty_lr_core::Location>::IS_NOOP;
    const MOVE_UNIT_LOCATION: bool = true;
    const HAS_SHARED_REDUCTIONS: bool = false;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(
        term: Self::Term,
        allocator: Self::Allocator,
    ) -> ::rusty_lr_core::parser::allocation::AllocResult<Self> {
        Ok(Self::__terminals(term))
    }
    #[inline]
    fn reduce_action(
        data_stack: &mut Vec<Self, __RustyLRAllocator>,
        location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        push_data: bool,
        rule_index: usize,
        location0: &Self::Location,
    ) -> Result<(), ::rusty_lr_core::parser::Failure<Self::ReduceActionError>> {
        match rule_index {
            0usize => {
                Self::reduce_Rule_0(data_stack, location_stack, push_data, location0)
            }
            1usize => {
                Self::reduce_Rule_1(data_stack, location_stack, push_data, location0)
            }
            2usize => {
                Self::reduce_RuleType_0(data_stack, location_stack, push_data, location0)
            }
            3usize => {
                Self::reduce_RuleType_1(data_stack, location_stack, push_data, location0)
            }
            4usize => {
                Self::reduce_RuleLines_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_RuleLines_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_RuleLine_0(data_stack, location_stack, push_data, location0)
            }
            7usize => {
                Self::reduce_PrecDef_0(data_stack, location_stack, push_data, location0)
            }
            8usize => {
                Self::reduce_PrecDef_1(data_stack, location_stack, push_data, location0)
            }
            9usize => {
                Self::reduce_PrecDef_2(data_stack, location_stack, push_data, location0)
            }
            10usize => {
                Self::reduce_PrecDef_3(data_stack, location_stack, push_data, location0)
            }
            11usize => {
                Self::reduce_PrecDef_4(data_stack, location_stack, push_data, location0)
            }
            12usize => {
                Self::reduce_MappedSymbol_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce_MappedSymbol_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce_MappedSymbol_2(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            15usize => {
                Self::reduce_TerminalSetItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            16usize => {
                Self::reduce_TerminalSetItem_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            17usize => {
                Self::reduce_TerminalSetItem_2(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            18usize => {
                Self::reduce_TerminalSetItem_3(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            19usize => {
                Self::reduce_TerminalSetItem_4(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            20usize => {
                Self::reduce_TerminalSetItem_5(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            21usize => {
                Self::reduce_TerminalSetItem_6(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            22usize => {
                Self::reduce_TerminalSetItem_7(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            23usize => {
                Self::reduce_TerminalSetItem_8(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            24usize => {
                Self::reduce_TerminalSet_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            25usize => {
                Self::reduce_TerminalSet_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            26usize => {
                Self::reduce_TerminalSet_2(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            27usize => {
                Self::reduce_Pattern_0(data_stack, location_stack, push_data, location0)
            }
            28usize => {
                Self::reduce_Pattern_1(data_stack, location_stack, push_data, location0)
            }
            29usize => {
                Self::reduce_Pattern_2(data_stack, location_stack, push_data, location0)
            }
            30usize => {
                Self::reduce_Pattern_3(data_stack, location_stack, push_data, location0)
            }
            31usize => {
                Self::reduce_Pattern_4(data_stack, location_stack, push_data, location0)
            }
            32usize => {
                Self::reduce_Pattern_5(data_stack, location_stack, push_data, location0)
            }
            33usize => {
                Self::reduce_Pattern_6(data_stack, location_stack, push_data, location0)
            }
            34usize => {
                Self::reduce_Pattern_7(data_stack, location_stack, push_data, location0)
            }
            35usize => {
                Self::reduce_Pattern_8(data_stack, location_stack, push_data, location0)
            }
            36usize => {
                Self::reduce_Pattern_9(data_stack, location_stack, push_data, location0)
            }
            37usize => {
                Self::reduce_Pattern_10(data_stack, location_stack, push_data, location0)
            }
            38usize => {
                Self::reduce_Pattern_11(data_stack, location_stack, push_data, location0)
            }
            39usize => {
                Self::reduce_Pattern_12(data_stack, location_stack, push_data, location0)
            }
            40usize => {
                Self::reduce_Pattern_13(data_stack, location_stack, push_data, location0)
            }
            41usize => {
                Self::reduce_Pattern_14(data_stack, location_stack, push_data, location0)
            }
            42usize => {
                Self::reduce_Pattern_15(data_stack, location_stack, push_data, location0)
            }
            43usize => {
                Self::reduce_Pattern_16(data_stack, location_stack, push_data, location0)
            }
            44usize => {
                Self::reduce_Pattern_17(data_stack, location_stack, push_data, location0)
            }
            45usize => {
                Self::reduce_Pattern_18(data_stack, location_stack, push_data, location0)
            }
            46usize => {
                Self::reduce_SepOptions_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            47usize => {
                Self::reduce_SepOptions_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            48usize => {
                Self::reduce_SepOptions_2(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            49usize => {
                Self::reduce_SepOptions_3(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            50usize => {
                Self::reduce_SepOptions_4(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            51usize => {
                Self::reduce_SepOptions_5(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce_SepOptions_6(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            53usize => {
                Self::reduce_SepQuantifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            54usize => {
                Self::reduce_SepQuantifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            55usize => {
                Self::reduce_SepTrailing_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce_Action_0(data_stack, location_stack, push_data, location0)
            }
            57usize => {
                Self::reduce_Action_1(data_stack, location_stack, push_data, location0)
            }
            58usize => {
                Self::reduce_Action_2(data_stack, location_stack, push_data, location0)
            }
            59usize => {
                Self::reduce_IdentOrLiteral_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            60usize => {
                Self::reduce_IdentOrLiteral_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            61usize => {
                Self::reduce_IdentOrLiteral_2(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            62usize => {
                Self::reduce_AllowTarget_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            63usize => {
                Self::reduce_AllowTarget_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            64usize => {
                Self::reduce_AllowTarget_2(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            65usize => {
                Self::reduce_AllowTarget_3(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            66usize => {
                Self::reduce_AllowTarget_4(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            67usize => {
                Self::reduce_AllowTarget_5(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            68usize => {
                Self::reduce_AllowTarget_6(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            69usize => {
                Self::reduce_RustCode_0(data_stack, location_stack, push_data, location0)
            }
            70usize => {
                Self::reduce_Prefix_0(data_stack, location_stack, push_data, location0)
            }
            72usize => {
                Self::reduce_Grammar_0(data_stack, location_stack, push_data, location0)
            }
            73usize => {
                Self::reduce_Grammar_1(data_stack, location_stack, push_data, location0)
            }
            74usize => {
                Self::reduce_Grammar_2(data_stack, location_stack, push_data, location0)
            }
            75usize => {
                Self::reduce_Grammar_3(data_stack, location_stack, push_data, location0)
            }
            76usize => {
                Self::reduce_Grammar_4(data_stack, location_stack, push_data, location0)
            }
            77usize => {
                Self::reduce_Grammar_5(data_stack, location_stack, push_data, location0)
            }
            78usize => {
                Self::reduce_Grammar_6(data_stack, location_stack, push_data, location0)
            }
            79usize => {
                Self::reduce_Grammar_7(data_stack, location_stack, push_data, location0)
            }
            80usize => {
                Self::reduce_Grammar_8(data_stack, location_stack, push_data, location0)
            }
            81usize => {
                Self::reduce_Grammar_9(data_stack, location_stack, push_data, location0)
            }
            82usize => {
                Self::reduce_Grammar_10(data_stack, location_stack, push_data, location0)
            }
            83usize => {
                Self::reduce_Grammar_11(data_stack, location_stack, push_data, location0)
            }
            84usize => {
                Self::reduce_Grammar_12(data_stack, location_stack, push_data, location0)
            }
            85usize => {
                Self::reduce_Grammar_13(data_stack, location_stack, push_data, location0)
            }
            86usize => {
                Self::reduce_Grammar_14(data_stack, location_stack, push_data, location0)
            }
            87usize => {
                Self::reduce_Grammar_15(data_stack, location_stack, push_data, location0)
            }
            88usize => {
                Self::reduce_Grammar_16(data_stack, location_stack, push_data, location0)
            }
            89usize => {
                Self::reduce_Grammar_17(data_stack, location_stack, push_data, location0)
            }
            90usize => {
                Self::reduce_Grammar_18(data_stack, location_stack, push_data, location0)
            }
            91usize => {
                Self::reduce_Grammar_19(data_stack, location_stack, push_data, location0)
            }
            92usize => {
                Self::reduce_Grammar_20(data_stack, location_stack, push_data, location0)
            }
            93usize => {
                Self::reduce_Grammar_21(data_stack, location_stack, push_data, location0)
            }
            94usize => {
                Self::reduce_Grammar_22(data_stack, location_stack, push_data, location0)
            }
            95usize => {
                Self::reduce_Grammar_23(data_stack, location_stack, push_data, location0)
            }
            96usize => {
                Self::reduce_Grammar_24(data_stack, location_stack, push_data, location0)
            }
            97usize => {
                Self::reduce_Grammar_25(data_stack, location_stack, push_data, location0)
            }
            98usize => {
                Self::reduce_Grammar_26(data_stack, location_stack, push_data, location0)
            }
            99usize => {
                Self::reduce_Grammar_27(data_stack, location_stack, push_data, location0)
            }
            100usize => {
                Self::reduce_Grammar_28(data_stack, location_stack, push_data, location0)
            }
            101usize => {
                Self::reduce_Grammar_29(data_stack, location_stack, push_data, location0)
            }
            102usize => {
                Self::reduce_Grammar_30(data_stack, location_stack, push_data, location0)
            }
            103usize => {
                Self::reduce_Grammar_31(data_stack, location_stack, push_data, location0)
            }
            104usize => {
                Self::reduce_Grammar_32(data_stack, location_stack, push_data, location0)
            }
            105usize => {
                Self::reduce_Grammar_33(data_stack, location_stack, push_data, location0)
            }
            106usize => {
                Self::reduce__MappedSymbolPlusInner18_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            107usize => {
                Self::reduce__MappedSymbolPlusInner18_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce__MappedSymbolStar19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce__PrecDefPlusInner20_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            111usize => {
                Self::reduce__PrecDefPlusInner20_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            113usize => {
                Self::reduce__PrecDefStar21_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            114usize => {
                Self::reduce__caretQuestion22_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            115usize => {
                Self::reduce__caretQuestion22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            116usize => {
                Self::reduce__TerminalSetItemPlusInner23_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            117usize => {
                Self::reduce__TerminalSetItemPlusInner23_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            119usize => {
                Self::reduce__TerminalSetItemStar24_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            120usize => {
                Self::reduce__PatternPlusInner25_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            121usize => {
                Self::reduce__PatternPlusInner25_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            123usize => {
                Self::reduce__PatternStar26_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            124usize => {
                Self::reduce___PatternStar26SepPlusInner27_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            125usize => {
                Self::reduce___PatternStar26SepPlusInner27_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            130usize => {
                Self::reduce__questionQuestion30_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            174usize => {
                Self::reduce___TermSet31PlusInner32_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            175usize => {
                Self::reduce___TermSet31PlusInner32_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            177usize => {
                Self::reduce__IdentOrLiteralPlusInner34_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            178usize => {
                Self::reduce__IdentOrLiteralPlusInner34_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            71usize | 108usize | 112usize | 118usize | 122usize | 126usize | 176usize
            | 179usize => {
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            128usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            127usize => {
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            _ => {
                unreachable!("Invalid Rule: {}", rule_index);
            }
        }
    }
    const HAS_LIST_FOLDS: bool = true;
    #[inline(always)]
    fn planned_list_fold(
        rule_index: usize,
    ) -> ::rusty_lr_core::parser::table::FoldAction {
        match rule_index {
            106usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(16777322u32)
            }
            107usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(33554539u32)
            }
            110usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(16777326u32)
            }
            111usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(33554543u32)
            }
            116usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(16777332u32)
            }
            117usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(33554549u32)
            }
            120usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(16777336u32)
            }
            121usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(33554553u32)
            }
            174usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(16777390u32)
            }
            175usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(33554607u32)
            }
            177usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(16777393u32)
            }
            178usize => {
                ::rusty_lr_core::parser::table::FoldAction::from_packed(33554610u32)
            }
            _ => ::rusty_lr_core::parser::table::FoldAction::None,
        }
    }
    #[inline]
    fn fold_init(
        data_stack: &mut Vec<Self, __RustyLRAllocator>,
        rule_index: usize,
    ) -> ::rusty_lr_core::parser::allocation::AllocResult<()> {
        let __rustylr_allocator = *data_stack.allocator();
        match rule_index {
            106usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant6(val) => *val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr_core::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant18(__res);
            }
            110usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant5(val) => *val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr_core::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant19(__res);
            }
            116usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant7(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr_core::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant21(__res);
            }
            120usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant9(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr_core::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant22(__res);
            }
            129usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                *slot = Self::__variant20(__res);
            }
            174usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr_core::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant24(__res);
            }
            177usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant14(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr_core::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant25(__res);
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
    ) -> ::rusty_lr_core::parser::allocation::AllocResult<()> {
        let __rustylr_allocator = *data_stack.allocator();
        match rule_index {
            107usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant6(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant18(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            111usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant19(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            117usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant7(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant21(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            121usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant9(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant22(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            175usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant24(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            178usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant14(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant25(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
        Ok(())
    }
}
::rusty_lr_core::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (Lexed, "Lexed", false, & ["%tokentype",
    "[^semicolon]"]), (Parsed < RuleDefArgs >, "Parsed<RuleDefArgs>", true, & ["Rule"]),
    (Option < Group >, "Option<Group>", false, & ["RuleType"]), (Parsed < Vec <
    RuleLineArgs >>, "Parsed<Vec<RuleLineArgs>>", false, & ["RuleLines"]), (Parsed <
    RuleLineArgs >, "Parsed<RuleLineArgs>", true, & ["RuleLine"]), (Parsed <
    PrecDPrecArgs >, "Parsed<PrecDPrecArgs>", true, & ["PrecDef"]), (Parsed < (Option <
    Located < String >>, PatternArgs) >,
    "Parsed<(Option<Located<String>>, PatternArgs)>", true, & ["MappedSymbol"]), (Parsed
    < TerminalSetItem >, "Parsed<TerminalSetItem>", false, & ["TerminalSetItem"]),
    (Parsed < TerminalSet >, "Parsed<TerminalSet>", false, & ["TerminalSet"]), (Parsed <
    PatternArgs >, "Parsed<PatternArgs>", false, & ["Pattern"]), (Parsed < (bool, bool,
    Option < Location >) >, "Parsed<(bool, bool, Option<Location>)>", false, &
    ["SepOptions"]), ((bool, bool), "(bool, bool)", false, & ["SepQuantifier"]), (Parsed
    < Option < Location >>, "Parsed<Option<Location>>", false, & ["SepTrailing"]),
    (Parsed < Option < Group >>, "Parsed<Option<Group>>", false, & ["Action"]),
    (IdentOrLiteral, "IdentOrLiteral", false, & ["IdentOrLiteral"]), (Parsed <
    AllowTarget >, "Parsed<AllowTarget>", false, & ["AllowTarget"]), (TokenStream,
    "TokenStream", false, & ["RustCode"]), (Box < GrammarArgs >, "Box<GrammarArgs>",
    false, & ["Grammar", "Prefix"]), (Vec < Parsed < (Option < Located < String >>,
    PatternArgs) >, __RustyLRAllocator >,
    "Vec<Parsed<(Option<Located<String>>, PatternArgs)>, $allocator>", false, &
    ["MappedSymbol*", "MappedSymbol+"]), (Vec < Parsed < PrecDPrecArgs >,
    __RustyLRAllocator >, "Vec<Parsed<PrecDPrecArgs>, $allocator>", false, & ["PrecDef*",
    "PrecDef+"]), (Option < Lexed >, "Option<Lexed>", false, & ["caret?", "question?"]),
    (Vec < Parsed < TerminalSetItem >, __RustyLRAllocator >,
    "Vec<Parsed<TerminalSetItem>, $allocator>", false, & ["TerminalSetItem*",
    "TerminalSetItem+"]), (Vec < Parsed < PatternArgs >, __RustyLRAllocator >,
    "Vec<Parsed<PatternArgs>, $allocator>", false, & ["Pattern*", "Pattern+"]), (Vec <
    Vec < Parsed < PatternArgs >, __RustyLRAllocator >, __RustyLRAllocator >,
    "Vec<Vec<Parsed<PatternArgs>, $allocator>, $allocator>", false, &
    ["$sep(Pattern*, pipe, +)"]), (Vec < Lexed, __RustyLRAllocator >,
    "Vec<Lexed, $allocator>", false, & ["[^semicolon]+"]), (Vec < IdentOrLiteral,
    __RustyLRAllocator >, "Vec<IdentOrLiteral, $allocator>", false, &
    ["IdentOrLiteral+"])
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr_core::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr_core::parser::table::FlatActions<u8, u8, 0usize, 0usize, false>,
>;
/// A lightweight parser struct that references the static parser tables and production rules.
///
/// Since this struct only holds `'static` references to shared, read-only static parser tables,
/// it is extremely cheap to instantiate, copy, or clone, and takes very little space.
#[allow(
    unused_braces,
    unused_parens,
    unused_variables,
    non_snake_case,
    unused_mut
)]
#[derive(Clone, Copy)]
pub struct Parser;
unsafe impl ::core::marker::Send for Parser {}
unsafe impl ::core::marker::Sync for Parser {}
#[rustfmt::skip]
impl Parser {
    const __ROWS: ::rusty_lr_core::parser::table::SerializedRows = ::rusty_lr_core::parser::table::SerializedRows {
        rule_names: &[
            0, 0, 1, 1, 2, 2, 3, 4, 4, 4, 4, 4, 5, 5, 5, 6, 6, 6, 6, 6, 6, 6, 6, 6, 7, 7,
            7, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 9, 9, 9, 9, 9, 9,
            9, 10, 10, 11, 12, 12, 12, 13, 13, 13, 14, 14, 14, 14, 14, 14, 14, 15, 16,
            16, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17,
            17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 17, 18, 18, 19,
            19, 20, 20, 21, 21, 22, 22, 23, 23, 24, 24, 25, 25, 26, 26, 27, 27, 28, 29,
            29, 30, 30, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31,
            31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31, 31,
            31, 31, 31, 31, 31, 31, 31, 31, 32, 32, 33, 34, 34, 35, 36,
        ],
        rule_lengths: &[
            5, 6, 1, 0, 3, 1, 3, 3, 3, 3, 3, 2, 1, 3, 3, 1, 3, 3, 1, 3, 3, 1, 3, 3, 4, 4,
            1, 1, 2, 3, 2, 3, 2, 3, 2, 3, 2, 1, 3, 3, 1, 1, 1, 1, 3, 8, 1, 2, 2, 4, 1, 2,
            4, 2, 2, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 3, 3, 1, 1, 0, 1, 2, 6, 5, 5, 6, 5,
            5, 5, 5, 4, 5, 5, 5, 5, 5, 5, 5, 4, 5, 4, 4, 5, 5, 5, 5, 4, 5, 5, 5, 8, 8, 5,
            4, 4, 1, 2, 1, 0, 1, 2, 1, 0, 1, 0, 1, 2, 1, 0, 1, 2, 1, 0, 1, 3, 1, 1, 0, 1,
            0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 2, 1, 3,
        ],
        shift_term_data: &[
            2147516462, 2147581952, 3735556, 2147614735, 196610, 2147713024, 327687,
            360456, 2147909643, 2147942412, 2147975181, 2148007950, 557073, 589843,
            262149, 2147778560, 327687, 360456, 2147909643, 2147942412, 2147975181,
            2148007950, 557073, 589843, 2150170668, 2147778560, 327687, 360456,
            2147909643, 2147942412, 2147975181, 2148007950, 557073, 589843, 2147778560,
            327687, 360456, 2147909643, 2147942412, 2147975181, 2148007950, 557073,
            589843, 2148892716, 2148106246, 2148171776, 2148302859, 2148433933,
            2148565036, 720939, 2148237312, 2148270124, 852011, 2148368395, 2148401196,
            983083, 2148499469, 2148532268, 1114132, 2148171776, 2148302859, 2148433933,
            1277972, 1376265, 2148991014, 1572903, 1638440, 1703977, 2149220394, 1802283,
            2147778560, 327687, 360456, 2147909643, 2147942412, 2147975181, 2148007950,
            557073, 589843, 1441810, 2148991014, 1572903, 1638440, 1703977, 2149220394,
            1802283, 1540136, 1605672, 1671208, 1769512, 2147778560, 327687, 360456,
            2147909643, 2147942412, 2147975181, 2148007950, 557073, 589843, 2148991014,
            1572903, 1638440, 1703977, 2149220394, 2147778560, 327687, 360456,
            2147909643, 2147942412, 2147975181, 2148007950, 557073, 589843, 2148991014,
            1572903, 1638440, 1703977, 2149220394, 1802283, 1998851, 2147778560, 327687,
            360456, 2147909643, 2147942412, 2147975181, 2148007950, 557073, 589843,
            2097170, 2162697, 2148991014, 1572903, 1638440, 1703977, 2149220394, 1802283,
            2150039596, 2149679104, 2228262, 2293799, 2149842988, 2149744680, 2149810216,
            2424841, 2149679104, 2149941292, 2621458, 2148991014, 1572903, 1638440,
            1703977, 2149220394, 1802283, 2785283, 3604517, 2151120940, 2147713024,
            327687, 360456, 2147909643, 2147942412, 2147975181, 2148007950, 557073,
            589843, 2148991014, 1572903, 1638440, 1703977, 2149220394, 1802283,
            2147713024, 327687, 360456, 2147909643, 2147942412, 2147975181, 2148007950,
            557073, 589843, 3014660, 3047454, 3244065, 2150826028, 2150563840,
            2150596619, 2150629389, 2150662188, 2150760458, 2150793260, 3014660,
            2150989840, 2151022636, 3670053, 2151251968, 3833877, 4096022, 4259863,
            4620312, 4816921, 4980762, 5111835, 5242908, 5373981, 5505055, 5668896,
            5832738, 5963811, 6586404, 2154233900, 3801125, 2150563840, 2150596619,
            2150629389, 2151350316, 3899429, 2150563840, 2150596619, 2150629389, 4063269,
            2150563840, 2150596619, 2150629389, 2151612460, 4161573, 4227109, 2151776256,
            2152038444, 2151907328, 2151907329, 2151907330, 2151907331, 2151907332,
            2151907333, 2151907334, 2151907335, 2151907336, 2151907337, 2151907338,
            2151907339, 2151907340, 2151907341, 2151907342, 2151907343, 2151907344,
            2151907345, 2151907346, 2151907347, 2151907348, 2151907349, 2151907350,
            2151907351, 2151907352, 2151907353, 2151907354, 2151907355, 2151907356,
            2151907357, 2151907358, 2151907359, 2151907360, 2151907361, 2151907362,
            2151907363, 2151907364, 4325413, 2151907366, 2151907367, 2151907368,
            2151907369, 2151907370, 2151907371, 4390949, 2151972864, 2151972865,
            2151972866, 2151972867, 2151972868, 2151972869, 2151972870, 2151972871,
            2151972872, 2151972873, 2151972874, 2151972875, 2151972876, 2151972877,
            2151972878, 2151972879, 2151972880, 2151972881, 2151972882, 2151972883,
            2151972884, 2151972885, 2151972886, 2151972887, 2151972888, 2151972889,
            2151972890, 2151972891, 2151972892, 2151972893, 2151972894, 2151972895,
            2151972896, 2151972897, 2151972898, 2151972899, 2151972900, 2151972902,
            2151972903, 2151972904, 2151972905, 2151972906, 2151972907, 4587557,
            2152136704, 2152235052, 2150989840, 2151022636, 4718629, 4784165, 2152333312,
            2152398892, 4882469, 4948005, 2151907328, 2151907329, 2151907330, 2151907331,
            2151907332, 2151907333, 2151907334, 2151907335, 2151907336, 2151907337,
            2151907338, 2151907339, 2151907340, 2151907341, 2151907342, 2151907343,
            2151907344, 2151907345, 2151907346, 2151907347, 2151907348, 2151907349,
            2151907350, 2151907351, 2151907352, 2151907353, 2151907354, 2151907355,
            2151907356, 2151907357, 2151907358, 2151907359, 2151907360, 2151907361,
            2151907362, 2151907363, 2151907364, 5013541, 2151907366, 2151907367,
            2151907368, 2151907369, 2151907370, 2151907371, 5079077, 2151907328,
            2151907329, 2151907330, 2151907331, 2151907332, 2151907333, 2151907334,
            2151907335, 2151907336, 2151907337, 2151907338, 2151907339, 2151907340,
            2151907341, 2151907342, 2151907343, 2151907344, 2151907345, 2151907346,
            2151907347, 2151907348, 2151907349, 2151907350, 2151907351, 2151907352,
            2151907353, 2151907354, 2151907355, 2151907356, 2151907357, 2151907358,
            2151907359, 2151907360, 2151907361, 2151907362, 2151907363, 2151907364,
            5144613, 2151907366, 2151907367, 2151907368, 2151907369, 2151907370,
            2151907371, 5210149, 2151907328, 2151907329, 2151907330, 2151907331,
            2151907332, 2151907333, 2151907334, 2151907335, 2151907336, 2151907337,
            2151907338, 2151907339, 2151907340, 2151907341, 2151907342, 2151907343,
            2151907344, 2151907345, 2151907346, 2151907347, 2151907348, 2151907349,
            2151907350, 2151907351, 2151907352, 2151907353, 2151907354, 2151907355,
            2151907356, 2151907357, 2151907358, 2151907359, 2151907360, 2151907361,
            2151907362, 2151907363, 2151907364, 5275685, 2151907366, 2151907367,
            2151907368, 2151907369, 2151907370, 2151907371, 5341221, 5406757, 2152923180,
            5472293, 2150563840, 2150596619, 2150629389, 2153021484, 5570597, 5636133,
            2153185280, 2153250860, 5734437, 5799973, 2151907328, 2151907329, 2151907330,
            2151907331, 2151907332, 2151907333, 2151907334, 2151907335, 2151907336,
            2151907337, 2151907338, 2151907339, 2151907340, 2151907341, 2151907342,
            2151907343, 2151907344, 2151907345, 2151907346, 2151907347, 2151907348,
            2151907349, 2151907350, 2151907351, 2151907352, 2151907353, 2151907354,
            2151907355, 2151907356, 2151907357, 2151907358, 2151907359, 2151907360,
            2151907361, 2151907362, 2151907363, 2151907364, 5865509, 2151907366,
            2151907367, 2151907368, 2151907369, 2151907370, 2151907371, 5931045,
            2153480192, 2154004524, 6029329, 6488101, 2153545728, 327687, 6094856,
            2153611275, 2153709581, 589843, 2153807916, 6160427, 2153676811, 6258731,
            2153775117, 6553637, 2154102784, 2154168364, 6651941, 6717477, 6783013,
            2154364973,
        ],
        shift_term_offsets: &[
            0, 1, 1, 3, 4, 4, 5, 14, 15, 25, 25, 25, 25, 34, 34, 34, 34, 34, 44, 45, 45,
            49, 50, 52, 52, 52, 53, 55, 55, 55, 56, 58, 58, 58, 59, 59, 59, 62, 62, 63,
            63, 63, 70, 79, 80, 80, 86, 87, 87, 88, 88, 89, 89, 89, 90, 90, 99, 104, 113,
            119, 119, 120, 129, 129, 130, 130, 138, 142, 142, 143, 143, 144, 144, 144,
            145, 147, 147, 147, 147, 147, 148, 148, 148, 148, 154, 157, 166, 166, 166,
            172, 181, 181, 182, 185, 189, 189, 189, 189, 189, 189, 191, 191, 191, 191,
            191, 192, 192, 194, 194, 194, 194, 194, 195, 195, 195, 211, 212, 212, 216,
            217, 217, 217, 220, 220, 221, 221, 225, 226, 226, 227, 227, 229, 273, 273,
            274, 274, 274, 317, 317, 317, 318, 318, 320, 322, 323, 323, 324, 324, 326,
            327, 327, 328, 328, 372, 372, 373, 373, 417, 417, 418, 418, 462, 462, 463,
            463, 465, 465, 466, 466, 470, 471, 471, 472, 472, 474, 475, 475, 476, 476,
            520, 520, 521, 521, 523, 525, 532, 532, 532, 533, 534, 534, 535, 536, 536,
            536, 536, 536, 536, 536, 536, 537, 537, 539, 540, 540, 541, 541, 542, 542,
            542, 543, 543,
        ],
        shift_term_folds: &[142, 16777345, 143, 16777345],
        shift_nonterm_data: &[
            2147549200, 2154332177, 2154299392, 2147647489, 2150236162, 2151186435,
            2150334469, 2148794375, 2150367240, 2150400018, 2150465555, 2148794375,
            2150203400, 2148794375, 2148827144, 2148794375, 2148958216, 2149351449,
            2149416986, 2149449755, 2149548060, 2148139030, 2148630534, 2148663319,
            2148728856, 2148696070, 2148794375, 2149613576, 2148794375, 2149318664,
            2148794375, 2149384200, 2148794375, 2148958216, 2149351449, 2149515290,
            2150072329, 2150137885, 2149875722, 2150006795, 2149744670, 2149810206,
            2149974027, 2150301699, 2150334469, 2148794375, 2150367240, 2150400018,
            2150465555, 2150432773, 2148794375, 2150367240, 2150858756, 2150891540,
            2150957077, 2150694925, 2150924292, 2151055372, 2151415821, 2151448610,
            2151514147, 2151481357, 2151415821, 2151448610, 2151677987, 2151841807,
            2151907359, 2151940128, 2152005665, 2151972895, 2152169484, 2152529935,
            2151907359, 2151940128, 2152005665, 2152661007, 2151907359, 2151940128,
            2152005665, 2152792079, 2151907359, 2151940128, 2152005665, 2151415821,
            2151448610, 2153087011, 2153381903, 2151907359, 2151940128, 2152005665,
            2153873415, 2153906190,
        ],
        shift_nonterm_offsets: &[
            0, 0, 2, 3, 4, 4, 4, 11, 11, 13, 13, 13, 13, 15, 15, 15, 15, 15, 21, 22, 22,
            25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 26, 26, 26,
            26, 26, 26, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 30, 30, 32,
            32, 32, 32, 36, 36, 36, 36, 38, 40, 40, 41, 41, 42, 42, 42, 42, 43, 43, 43,
            43, 43, 43, 43, 43, 43, 43, 43, 49, 49, 49, 49, 52, 52, 55, 55, 56, 56, 56,
            56, 56, 56, 56, 56, 56, 56, 56, 57, 57, 58, 58, 58, 58, 58, 58, 58, 58, 58,
            58, 58, 61, 61, 61, 61, 62, 62, 62, 62, 65, 65, 65, 65, 65, 65, 69, 69, 69,
            69, 69, 70, 70, 70, 70, 70, 70, 71, 71, 71, 71, 71, 71, 71, 71, 71, 71, 75,
            75, 75, 75, 79, 79, 79, 79, 83, 83, 83, 83, 83, 83, 83, 83, 86, 86, 86, 86,
            86, 86, 86, 86, 86, 86, 90, 90, 90, 90, 90, 90, 92, 92, 92, 92, 92, 92, 92,
            92, 92, 92, 92, 92, 92, 92, 92, 92, 92, 92, 92, 92, 92, 92, 92, 92, 92, 92,
            92,
        ],
        reduce_data: &[
            0, 1, 70, 4, 1, 70, 2, 1, 3, 2, 1, 2, 3, 1, 109, 4, 1, 109, 16, 1, 109, 37,
            1, 109, 44, 1, 109, 0, 1, 27, 3, 1, 27, 4, 1, 27, 7, 1, 27, 8, 1, 27, 11, 1,
            27, 12, 1, 27, 13, 1, 27, 14, 1, 27, 16, 1, 27, 17, 1, 27, 19, 1, 27, 37, 1,
            27, 38, 1, 27, 39, 1, 27, 40, 1, 27, 41, 1, 27, 42, 1, 27, 43, 1, 27, 44, 1,
            27, 0, 1, 27, 3, 1, 27, 4, 1, 27, 7, 1, 27, 8, 1, 27, 9, 1, 27, 11, 1, 27,
            12, 1, 27, 13, 1, 27, 14, 1, 27, 16, 1, 27, 17, 1, 27, 18, 1, 27, 19, 1, 27,
            37, 1, 27, 38, 1, 27, 39, 1, 27, 40, 1, 27, 41, 1, 27, 42, 1, 27, 43, 1, 27,
            44, 1, 27, 0, 1, 26, 3, 1, 26, 4, 1, 26, 7, 1, 26, 8, 1, 26, 9, 1, 26, 11, 1,
            26, 12, 1, 26, 13, 1, 26, 14, 1, 26, 16, 1, 26, 17, 1, 26, 18, 1, 26, 19, 1,
            26, 37, 1, 26, 38, 1, 26, 39, 1, 26, 40, 1, 26, 41, 1, 26, 42, 1, 26, 43, 1,
            26, 44, 1, 26, 0, 1, 40, 3, 1, 40, 4, 1, 40, 7, 1, 40, 8, 1, 40, 9, 1, 40,
            11, 1, 40, 12, 1, 40, 13, 1, 40, 14, 1, 40, 16, 1, 40, 17, 1, 40, 18, 1, 40,
            19, 1, 40, 37, 1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40,
            43, 1, 40, 44, 1, 40, 0, 1, 41, 3, 1, 41, 4, 1, 41, 7, 1, 41, 8, 1, 41, 9, 1,
            41, 11, 1, 41, 12, 1, 41, 13, 1, 41, 14, 1, 41, 16, 1, 41, 17, 1, 41, 18, 1,
            41, 19, 1, 41, 37, 1, 41, 38, 1, 41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1,
            41, 43, 1, 41, 44, 1, 41, 0, 1, 42, 3, 1, 42, 4, 1, 42, 7, 1, 42, 8, 1, 42,
            9, 1, 42, 11, 1, 42, 12, 1, 42, 13, 1, 42, 14, 1, 42, 16, 1, 42, 17, 1, 42,
            18, 1, 42, 19, 1, 42, 37, 1, 42, 38, 1, 42, 39, 1, 42, 40, 1, 42, 41, 1, 42,
            42, 1, 42, 43, 1, 42, 44, 1, 42, 0, 1, 43, 3, 1, 43, 4, 1, 43, 7, 1, 43, 8,
            1, 43, 9, 1, 43, 11, 1, 43, 12, 1, 43, 13, 1, 43, 14, 1, 43, 16, 1, 43, 17,
            1, 43, 18, 1, 43, 19, 1, 43, 37, 1, 43, 38, 1, 43, 39, 1, 43, 40, 1, 43, 41,
            1, 43, 42, 1, 43, 43, 1, 43, 44, 1, 43, 3, 1, 123, 18, 1, 123, 0, 1, 115, 11,
            1, 115, 13, 1, 115, 20, 1, 115, 44, 1, 115, 0, 1, 114, 11, 1, 114, 13, 1,
            114, 20, 1, 114, 44, 1, 114, 20, 1, 119, 0, 1, 15, 11, 1, 15, 13, 1, 15, 20,
            1, 15, 0, 1, 16, 11, 1, 16, 13, 1, 16, 20, 1, 16, 0, 1, 17, 11, 1, 17, 13, 1,
            17, 20, 1, 17, 0, 1, 21, 11, 1, 21, 13, 1, 21, 20, 1, 21, 0, 1, 22, 11, 1,
            22, 13, 1, 22, 20, 1, 22, 0, 1, 23, 11, 1, 23, 13, 1, 23, 20, 1, 23, 0, 1,
            18, 11, 1, 18, 13, 1, 18, 20, 1, 18, 0, 1, 19, 11, 1, 19, 13, 1, 19, 20, 1,
            19, 0, 1, 20, 11, 1, 20, 13, 1, 20, 20, 1, 20, 0, 1, 25, 3, 1, 25, 4, 1, 25,
            7, 1, 25, 8, 1, 25, 9, 1, 25, 11, 1, 25, 12, 1, 25, 13, 1, 25, 14, 1, 25, 16,
            1, 25, 17, 1, 25, 18, 1, 25, 19, 1, 25, 37, 1, 25, 38, 1, 25, 39, 1, 25, 40,
            1, 25, 41, 1, 25, 42, 1, 25, 43, 1, 25, 44, 1, 25, 0, 1, 116, 11, 1, 116, 13,
            1, 116, 20, 1, 116, 20, 1, 118, 0, 1, 117, 11, 1, 117, 13, 1, 117, 20, 1,
            117, 0, 1, 24, 3, 1, 24, 4, 1, 24, 7, 1, 24, 8, 1, 24, 9, 1, 24, 11, 1, 24,
            12, 1, 24, 13, 1, 24, 14, 1, 24, 16, 1, 24, 17, 1, 24, 18, 1, 24, 19, 1, 24,
            37, 1, 24, 38, 1, 24, 39, 1, 24, 40, 1, 24, 41, 1, 24, 42, 1, 24, 43, 1, 24,
            44, 1, 24, 0, 1, 37, 3, 1, 37, 4, 1, 37, 7, 1, 37, 8, 1, 37, 9, 1, 37, 11, 1,
            37, 12, 1, 37, 13, 1, 37, 14, 1, 37, 16, 1, 37, 17, 1, 37, 18, 1, 37, 19, 1,
            37, 37, 1, 37, 38, 1, 37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1,
            37, 44, 1, 37, 0, 1, 39, 3, 1, 39, 4, 1, 39, 7, 1, 39, 8, 1, 39, 9, 1, 39,
            11, 1, 39, 12, 1, 39, 13, 1, 39, 14, 1, 39, 16, 1, 39, 17, 1, 39, 18, 1, 39,
            19, 1, 39, 37, 1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39,
            43, 1, 39, 44, 1, 39, 0, 1, 120, 3, 1, 120, 7, 1, 120, 8, 1, 120, 11, 1, 120,
            12, 1, 120, 13, 1, 120, 14, 1, 120, 17, 1, 120, 18, 1, 120, 19, 1, 120, 0, 1,
            30, 3, 1, 30, 4, 1, 30, 7, 1, 30, 8, 1, 30, 9, 1, 30, 11, 1, 30, 12, 1, 30,
            13, 1, 30, 14, 1, 30, 16, 1, 30, 17, 1, 30, 18, 1, 30, 19, 1, 30, 37, 1, 30,
            38, 1, 30, 39, 1, 30, 41, 1, 30, 42, 1, 30, 43, 1, 30, 44, 1, 30, 0, 1, 31,
            3, 1, 31, 4, 1, 31, 7, 1, 31, 8, 1, 31, 9, 1, 31, 11, 1, 31, 12, 1, 31, 13,
            1, 31, 14, 1, 31, 16, 1, 31, 17, 1, 31, 18, 1, 31, 19, 1, 31, 37, 1, 31, 38,
            1, 31, 39, 1, 31, 40, 1, 31, 41, 1, 31, 42, 1, 31, 43, 1, 31, 44, 1, 31, 0,
            1, 32, 3, 1, 32, 4, 1, 32, 7, 1, 32, 8, 1, 32, 9, 1, 32, 11, 1, 32, 12, 1,
            32, 13, 1, 32, 14, 1, 32, 16, 1, 32, 17, 1, 32, 18, 1, 32, 19, 1, 32, 37, 1,
            32, 38, 1, 32, 39, 1, 32, 41, 1, 32, 42, 1, 32, 43, 1, 32, 44, 1, 32, 0, 1,
            33, 3, 1, 33, 4, 1, 33, 7, 1, 33, 8, 1, 33, 9, 1, 33, 11, 1, 33, 12, 1, 33,
            13, 1, 33, 14, 1, 33, 16, 1, 33, 17, 1, 33, 18, 1, 33, 19, 1, 33, 37, 1, 33,
            38, 1, 33, 39, 1, 33, 40, 1, 33, 41, 1, 33, 42, 1, 33, 43, 1, 33, 44, 1, 33,
            0, 1, 34, 3, 1, 34, 4, 1, 34, 7, 1, 34, 8, 1, 34, 9, 1, 34, 11, 1, 34, 12, 1,
            34, 13, 1, 34, 14, 1, 34, 16, 1, 34, 17, 1, 34, 18, 1, 34, 19, 1, 34, 37, 1,
            34, 38, 1, 34, 39, 1, 34, 41, 1, 34, 42, 1, 34, 43, 1, 34, 44, 1, 34, 0, 1,
            35, 3, 1, 35, 4, 1, 35, 7, 1, 35, 8, 1, 35, 9, 1, 35, 11, 1, 35, 12, 1, 35,
            13, 1, 35, 14, 1, 35, 16, 1, 35, 17, 1, 35, 18, 1, 35, 19, 1, 35, 37, 1, 35,
            38, 1, 35, 39, 1, 35, 40, 1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35,
            0, 1, 36, 3, 1, 36, 4, 1, 36, 7, 1, 36, 8, 1, 36, 9, 1, 36, 11, 1, 36, 12, 1,
            36, 13, 1, 36, 14, 1, 36, 16, 1, 36, 17, 1, 36, 18, 1, 36, 19, 1, 36, 37, 1,
            36, 38, 1, 36, 39, 1, 36, 40, 1, 36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1,
            36, 0, 1, 28, 3, 1, 28, 4, 1, 28, 7, 1, 28, 8, 1, 28, 9, 1, 28, 11, 1, 28,
            12, 1, 28, 13, 1, 28, 14, 1, 28, 16, 1, 28, 17, 1, 28, 18, 1, 28, 19, 1, 28,
            37, 1, 28, 38, 1, 28, 39, 1, 28, 41, 1, 28, 42, 1, 28, 43, 1, 28, 44, 1, 28,
            0, 1, 29, 3, 1, 29, 4, 1, 29, 7, 1, 29, 8, 1, 29, 9, 1, 29, 11, 1, 29, 12, 1,
            29, 13, 1, 29, 14, 1, 29, 16, 1, 29, 17, 1, 29, 18, 1, 29, 19, 1, 29, 37, 1,
            29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29, 43, 1, 29, 44, 1,
            29, 0, 1, 44, 3, 1, 44, 4, 1, 44, 7, 1, 44, 8, 1, 44, 9, 1, 44, 11, 1, 44,
            12, 1, 44, 13, 1, 44, 14, 1, 44, 16, 1, 44, 17, 1, 44, 18, 1, 44, 19, 1, 44,
            37, 1, 44, 43, 1, 44, 44, 1, 44, 3, 1, 122, 18, 1, 122, 0, 1, 121, 3, 1, 121,
            7, 1, 121, 8, 1, 121, 11, 1, 121, 12, 1, 121, 13, 1, 121, 14, 1, 121, 17, 1,
            121, 18, 1, 121, 19, 1, 121, 3, 1, 124, 18, 1, 124, 18, 1, 126, 3, 1, 123,
            18, 1, 123, 3, 1, 125, 18, 1, 125, 0, 1, 38, 3, 1, 38, 4, 1, 38, 7, 1, 38, 8,
            1, 38, 9, 1, 38, 11, 1, 38, 12, 1, 38, 13, 1, 38, 14, 1, 38, 16, 1, 38, 17,
            1, 38, 18, 1, 38, 19, 1, 38, 37, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41,
            1, 38, 42, 1, 38, 43, 1, 38, 44, 1, 38, 18, 1, 128, 18, 1, 127, 18, 1, 55, 9,
            1, 130, 18, 1, 130, 9, 1, 53, 18, 1, 53, 9, 1, 130, 18, 1, 130, 9, 1, 54, 18,
            1, 54, 18, 1, 51, 18, 1, 48, 18, 1, 52, 18, 1, 49, 18, 1, 47, 18, 1, 50, 0,
            1, 45, 3, 1, 45, 4, 1, 45, 7, 1, 45, 8, 1, 45, 9, 1, 45, 11, 1, 45, 12, 1,
            45, 13, 1, 45, 14, 1, 45, 16, 1, 45, 17, 1, 45, 18, 1, 45, 19, 1, 45, 37, 1,
            45, 38, 1, 45, 39, 1, 45, 40, 1, 45, 41, 1, 45, 42, 1, 45, 43, 1, 45, 44, 1,
            45, 18, 1, 46, 0, 1, 14, 3, 1, 14, 4, 1, 14, 7, 1, 14, 8, 1, 14, 11, 1, 14,
            12, 1, 14, 13, 1, 14, 14, 1, 14, 16, 1, 14, 17, 1, 14, 19, 1, 14, 37, 1, 14,
            44, 1, 14, 0, 1, 13, 3, 1, 13, 4, 1, 13, 7, 1, 13, 8, 1, 13, 11, 1, 13, 12,
            1, 13, 13, 1, 13, 14, 1, 13, 16, 1, 13, 17, 1, 13, 19, 1, 13, 37, 1, 13, 44,
            1, 13, 3, 1, 109, 4, 1, 109, 16, 1, 109, 37, 1, 109, 44, 1, 109, 3, 1, 4, 37,
            1, 4, 44, 1, 4, 0, 1, 106, 3, 1, 106, 4, 1, 106, 7, 1, 106, 8, 1, 106, 11, 1,
            106, 12, 1, 106, 13, 1, 106, 14, 1, 106, 16, 1, 106, 17, 1, 106, 19, 1, 106,
            37, 1, 106, 44, 1, 106, 0, 1, 12, 3, 1, 12, 4, 1, 12, 7, 1, 12, 8, 1, 12, 11,
            1, 12, 12, 1, 12, 13, 1, 12, 14, 1, 12, 16, 1, 12, 17, 1, 12, 19, 1, 12, 37,
            1, 12, 44, 1, 12, 3, 1, 108, 4, 1, 108, 16, 1, 108, 37, 1, 108, 44, 1, 108,
            0, 1, 107, 3, 1, 107, 4, 1, 107, 7, 1, 107, 8, 1, 107, 11, 1, 107, 12, 1,
            107, 13, 1, 107, 14, 1, 107, 16, 1, 107, 17, 1, 107, 19, 1, 107, 37, 1, 107,
            44, 1, 107, 3, 1, 113, 16, 1, 113, 37, 1, 113, 44, 1, 113, 0, 1, 59, 3, 1,
            59, 4, 1, 59, 11, 1, 59, 13, 1, 59, 16, 1, 59, 37, 1, 59, 44, 1, 59, 0, 1,
            60, 3, 1, 60, 4, 1, 60, 11, 1, 60, 13, 1, 60, 16, 1, 60, 37, 1, 60, 44, 1,
            60, 0, 1, 61, 3, 1, 61, 4, 1, 61, 11, 1, 61, 13, 1, 61, 16, 1, 61, 37, 1, 61,
            44, 1, 61, 3, 1, 8, 4, 1, 8, 16, 1, 8, 37, 1, 8, 44, 1, 8, 3, 1, 7, 4, 1, 7,
            16, 1, 7, 37, 1, 7, 44, 1, 7, 3, 1, 9, 4, 1, 9, 16, 1, 9, 37, 1, 9, 44, 1, 9,
            3, 1, 10, 4, 1, 10, 16, 1, 10, 37, 1, 10, 44, 1, 10, 3, 1, 11, 4, 1, 11, 16,
            1, 11, 37, 1, 11, 44, 1, 11, 3, 1, 110, 4, 1, 110, 16, 1, 110, 37, 1, 110,
            44, 1, 110, 3, 1, 112, 16, 1, 112, 37, 1, 112, 44, 1, 112, 3, 1, 111, 4, 1,
            111, 16, 1, 111, 37, 1, 111, 44, 1, 111, 3, 1, 58, 37, 1, 58, 3, 1, 56, 37,
            1, 56, 44, 1, 56, 3, 1, 57, 37, 1, 57, 44, 1, 57, 3, 1, 6, 37, 1, 6, 44, 1,
            6, 0, 1, 0, 4, 1, 0, 45, 1, 0, 0, 1, 1, 4, 1, 1, 45, 1, 1, 3, 1, 5, 37, 1, 5,
            44, 1, 5, 0, 1, 104, 4, 1, 104, 45, 1, 104, 0, 1, 83, 4, 1, 83, 45, 1, 83, 0,
            1, 177, 11, 1, 177, 13, 1, 177, 37, 1, 177, 37, 1, 179, 0, 1, 178, 11, 1,
            178, 13, 1, 178, 37, 1, 178, 0, 1, 82, 4, 1, 82, 45, 1, 82, 0, 1, 85, 4, 1,
            85, 45, 1, 85, 0, 1, 84, 4, 1, 84, 45, 1, 84, 0, 1, 74, 4, 1, 74, 45, 1, 74,
            0, 1, 73, 4, 1, 73, 45, 1, 73, 0, 1, 174, 1, 1, 174, 2, 1, 174, 3, 1, 174, 4,
            1, 174, 5, 1, 174, 6, 1, 174, 7, 1, 174, 8, 1, 174, 9, 1, 174, 10, 1, 174,
            11, 1, 174, 12, 1, 174, 13, 1, 174, 14, 1, 174, 15, 1, 174, 16, 1, 174, 17,
            1, 174, 18, 1, 174, 19, 1, 174, 20, 1, 174, 21, 1, 174, 22, 1, 174, 23, 1,
            174, 24, 1, 174, 25, 1, 174, 26, 1, 174, 27, 1, 174, 28, 1, 174, 29, 1, 174,
            30, 1, 174, 31, 1, 174, 32, 1, 174, 33, 1, 174, 34, 1, 174, 35, 1, 174, 36,
            1, 174, 37, 1, 174, 38, 1, 174, 39, 1, 174, 40, 1, 174, 41, 1, 174, 42, 1,
            174, 43, 1, 174, 37, 1, 176, 0, 1, 175, 1, 1, 175, 2, 1, 175, 3, 1, 175, 4,
            1, 175, 5, 1, 175, 6, 1, 175, 7, 1, 175, 8, 1, 175, 9, 1, 175, 10, 1, 175,
            11, 1, 175, 12, 1, 175, 13, 1, 175, 14, 1, 175, 15, 1, 175, 16, 1, 175, 17,
            1, 175, 18, 1, 175, 19, 1, 175, 20, 1, 175, 21, 1, 175, 22, 1, 175, 23, 1,
            175, 24, 1, 175, 25, 1, 175, 26, 1, 175, 27, 1, 175, 28, 1, 175, 29, 1, 175,
            30, 1, 175, 31, 1, 175, 32, 1, 175, 33, 1, 175, 34, 1, 175, 35, 1, 175, 36,
            1, 175, 37, 1, 175, 38, 1, 175, 39, 1, 175, 40, 1, 175, 41, 1, 175, 42, 1,
            175, 43, 1, 175, 37, 1, 69, 0, 1, 75, 4, 1, 75, 45, 1, 75, 37, 1, 58, 0, 1,
            76, 4, 1, 76, 45, 1, 76, 0, 1, 77, 4, 1, 77, 45, 1, 77, 0, 1, 78, 4, 1, 78,
            45, 1, 78, 0, 1, 79, 4, 1, 79, 45, 1, 79, 0, 1, 81, 4, 1, 81, 45, 1, 81, 0,
            1, 80, 4, 1, 80, 45, 1, 80, 0, 1, 89, 4, 1, 89, 45, 1, 89, 0, 1, 88, 4, 1,
            88, 45, 1, 88, 0, 1, 91, 4, 1, 91, 45, 1, 91, 0, 1, 90, 4, 1, 90, 45, 1, 90,
            0, 1, 92, 4, 1, 92, 45, 1, 92, 0, 1, 93, 4, 1, 93, 45, 1, 93, 0, 1, 87, 4, 1,
            87, 45, 1, 87, 0, 1, 86, 4, 1, 86, 45, 1, 86, 0, 1, 94, 4, 1, 94, 45, 1, 94,
            0, 1, 95, 4, 1, 95, 45, 1, 95, 0, 1, 97, 4, 1, 97, 45, 1, 97, 0, 1, 96, 4, 1,
            96, 45, 1, 96, 18, 1, 62, 18, 1, 63, 18, 1, 64, 18, 1, 67, 18, 1, 65, 18, 1,
            66, 0, 1, 102, 4, 1, 102, 45, 1, 102, 18, 1, 68, 0, 1, 101, 4, 1, 101, 45, 1,
            101, 0, 1, 100, 4, 1, 100, 45, 1, 100, 0, 1, 103, 4, 1, 103, 45, 1, 103, 0,
            1, 98, 4, 1, 98, 45, 1, 98, 0, 1, 99, 4, 1, 99, 45, 1, 99, 0, 1, 105, 4, 1,
            105, 45, 1, 105, 0, 1, 72, 4, 1, 72, 45, 1, 72, 0, 1, 71, 4, 1, 71,
        ],
        reduce_offsets: &[
            0, 0, 6, 6, 9, 12, 12, 27, 87, 87, 153, 219, 219, 219, 285, 351, 417, 483,
            489, 504, 519, 522, 534, 534, 546, 558, 570, 570, 582, 594, 606, 606, 618,
            630, 630, 696, 708, 711, 723, 723, 789, 855, 855, 855, 855, 921, 954, 1017,
            1083, 1146, 1212, 1275, 1341, 1407, 1470, 1536, 1536, 1587, 1593, 1626, 1632,
            1635, 1641, 1647, 1647, 1713, 1716, 1719, 1722, 1728, 1734, 1740, 1746, 1749,
            1752, 1752, 1755, 1758, 1761, 1764, 1764, 1830, 1833, 1875, 1917, 1917, 1932,
            1941, 1983, 2025, 2040, 2082, 2094, 2094, 2094, 2118, 2142, 2166, 2181, 2196,
            2196, 2211, 2226, 2241, 2256, 2268, 2283, 2289, 2298, 2307, 2316, 2325, 2325,
            2334, 2343, 2343, 2343, 2352, 2352, 2352, 2361, 2373, 2376, 2388, 2388, 2397,
            2397, 2397, 2406, 2406, 2415, 2415, 2415, 2424, 2424, 2433, 2565, 2568, 2700,
            2703, 2703, 2712, 2712, 2715, 2715, 2724, 2724, 2733, 2733, 2733, 2742, 2742,
            2751, 2751, 2760, 2760, 2769, 2769, 2778, 2778, 2787, 2787, 2796, 2796, 2805,
            2805, 2814, 2814, 2823, 2823, 2823, 2832, 2832, 2841, 2841, 2841, 2850, 2850,
            2859, 2859, 2868, 2868, 2877, 2877, 2877, 2877, 2880, 2883, 2886, 2886, 2889,
            2892, 2892, 2895, 2895, 2904, 2907, 2907, 2916, 2925, 2925, 2934, 2934, 2934,
            2943, 2943, 2952, 2952, 2961, 2970, 2976, 2976,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr_core::parser::Parser for Parser {
    type Term = Lexed;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u8;
    type ReduceRules = u8;
    type Tables = Tables;
    const ERROR_USED: bool = true;
    const HAS_CONFLICTS: bool = false;
    const HAS_CHAINS: bool = true;
    const HAS_TERMINAL_FOLDS: bool = true;
    const DIRECT: Option<::rusty_lr_core::parser::table::DirectTables> = {
        static ACTIONS: [u32; 9917usize] = Parser::__ROWS.actions::<9917usize>(47usize);
        static GOTOS: [u16; 7807usize] = Parser::__ROWS.gotos::<7807usize>(37usize);
        Some(::rusty_lr_core::parser::table::DirectTables {
            width: 47usize,
            goto_width: 37usize,
            actions: &ACTIONS,
            gotos: &GOTOS,
            folds: Self::__ROWS.shift_term_folds,
        })
    };
    fn get_tables() -> &'static Tables {
        use ::rusty_lr_core::parser::table::{
            ChainStep, RuleInfo, ShiftTarget, StaticState,
        };
        #[allow(long_running_const_eval)]
        static TABLES: Tables = {
            let names = Parser::__ROWS.rule_names;
            let lengths = Parser::__ROWS.rule_lengths;
            let mut rules = [RuleInfo {
                lhs: NonTerminals::from_usize(0),
                len: 0,
            }; 181usize];
            let mut i = 0;
            while i < 181usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 211usize];
            states[210usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[11, 12, 2, 193, 194, 2, 196, 197, 2];
            const STEPS: &[u16] = &[32768, 17, 18, 37, 18, 37];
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
                actions: {
                    #[allow(unused_imports)]
                    use ::rusty_lr_core::parser::table::{
                        FlatActions, FoldAction, StaticRows, StaticRules, TermAction,
                    };
                    FlatActions {
                        terms: StaticRows {
                            values: &{
                                let mut values = [const { None }; 6290usize];
                                values[0] = Some(
                                    TermAction::Shift(ShiftTarget::new(1, true)),
                                );
                                values[1] = Some(TermAction::Reduce(70));
                                values[5] = Some(TermAction::Reduce(70));
                                values[6] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, true)),
                                );
                                values[10] = Some(
                                    TermAction::Shift(ShiftTarget::new(114, false)),
                                );
                                values[11] = Some(TermAction::Reduce(3));
                                values[24] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[25] = Some(TermAction::Reduce(2));
                                values[26] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[27] = Some(
                                    TermAction::Shift(ShiftTarget::new(7, true)),
                                );
                                values[30] = Some(TermAction::Reduce(109));
                                values[31] = Some(TermAction::Reduce(109));
                                values[34] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[35] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[38] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[39] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[40] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[41] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, true)),
                                );
                                values[43] = Some(TermAction::Reduce(109));
                                values[44] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[46] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[64] = Some(TermAction::Reduce(109));
                                values[71] = Some(TermAction::Reduce(109));
                                values[72] = Some(TermAction::Reduce(27));
                                values[75] = Some(TermAction::Reduce(27));
                                values[76] = Some(TermAction::Reduce(27));
                                values[77] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[79] = Some(TermAction::Reduce(27));
                                values[80] = Some(TermAction::Reduce(27));
                                values[83] = Some(TermAction::Reduce(27));
                                values[84] = Some(TermAction::Reduce(27));
                                values[85] = Some(TermAction::Reduce(27));
                                values[86] = Some(TermAction::Reduce(27));
                                values[88] = Some(TermAction::Reduce(27));
                                values[89] = Some(TermAction::Reduce(27));
                                values[91] = Some(TermAction::Reduce(27));
                                values[109] = Some(TermAction::Reduce(27));
                                values[110] = Some(TermAction::Reduce(27));
                                values[111] = Some(TermAction::Reduce(27));
                                values[112] = Some(TermAction::Reduce(27));
                                values[113] = Some(TermAction::Reduce(27));
                                values[114] = Some(TermAction::Reduce(27));
                                values[115] = Some(TermAction::Reduce(27));
                                values[116] = Some(TermAction::Reduce(27));
                                values[117] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, true)),
                                );
                                values[124] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[125] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[128] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[129] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[130] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[131] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, true)),
                                );
                                values[134] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[136] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[161] = Some(
                                    TermAction::Shift(ShiftTarget::new(82, true)),
                                );
                                values[162] = Some(TermAction::Reduce(27));
                                values[165] = Some(TermAction::Reduce(27));
                                values[166] = Some(TermAction::Reduce(27));
                                values[169] = Some(TermAction::Reduce(27));
                                values[170] = Some(TermAction::Reduce(27));
                                values[171] = Some(TermAction::Reduce(27));
                                values[173] = Some(TermAction::Reduce(27));
                                values[174] = Some(TermAction::Reduce(27));
                                values[175] = Some(TermAction::Reduce(27));
                                values[176] = Some(TermAction::Reduce(27));
                                values[178] = Some(TermAction::Reduce(27));
                                values[179] = Some(TermAction::Reduce(27));
                                values[180] = Some(TermAction::Reduce(27));
                                values[181] = Some(TermAction::Reduce(27));
                                values[199] = Some(TermAction::Reduce(27));
                                values[200] = Some(TermAction::Reduce(27));
                                values[201] = Some(TermAction::Reduce(27));
                                values[202] = Some(TermAction::Reduce(27));
                                values[203] = Some(TermAction::Reduce(27));
                                values[204] = Some(TermAction::Reduce(27));
                                values[205] = Some(TermAction::Reduce(27));
                                values[206] = Some(TermAction::Reduce(27));
                                values[207] = Some(TermAction::Reduce(26));
                                values[210] = Some(TermAction::Reduce(26));
                                values[211] = Some(TermAction::Reduce(26));
                                values[214] = Some(TermAction::Reduce(26));
                                values[215] = Some(TermAction::Reduce(26));
                                values[216] = Some(TermAction::Reduce(26));
                                values[218] = Some(TermAction::Reduce(26));
                                values[219] = Some(TermAction::Reduce(26));
                                values[220] = Some(TermAction::Reduce(26));
                                values[221] = Some(TermAction::Reduce(26));
                                values[223] = Some(TermAction::Reduce(26));
                                values[224] = Some(TermAction::Reduce(26));
                                values[225] = Some(TermAction::Reduce(26));
                                values[226] = Some(TermAction::Reduce(26));
                                values[244] = Some(TermAction::Reduce(26));
                                values[245] = Some(TermAction::Reduce(26));
                                values[246] = Some(TermAction::Reduce(26));
                                values[247] = Some(TermAction::Reduce(26));
                                values[248] = Some(TermAction::Reduce(26));
                                values[249] = Some(TermAction::Reduce(26));
                                values[250] = Some(TermAction::Reduce(26));
                                values[251] = Some(TermAction::Reduce(26));
                                values[252] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, true)),
                                );
                                values[259] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[260] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[263] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[264] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[265] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[266] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, true)),
                                );
                                values[269] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[271] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[272] = Some(TermAction::Reduce(40));
                                values[275] = Some(TermAction::Reduce(40));
                                values[276] = Some(TermAction::Reduce(40));
                                values[279] = Some(TermAction::Reduce(40));
                                values[280] = Some(TermAction::Reduce(40));
                                values[281] = Some(TermAction::Reduce(40));
                                values[283] = Some(TermAction::Reduce(40));
                                values[284] = Some(TermAction::Reduce(40));
                                values[285] = Some(TermAction::Reduce(40));
                                values[286] = Some(TermAction::Reduce(40));
                                values[288] = Some(TermAction::Reduce(40));
                                values[289] = Some(TermAction::Reduce(40));
                                values[290] = Some(TermAction::Reduce(40));
                                values[291] = Some(TermAction::Reduce(40));
                                values[309] = Some(TermAction::Reduce(40));
                                values[310] = Some(TermAction::Reduce(40));
                                values[311] = Some(TermAction::Reduce(40));
                                values[312] = Some(TermAction::Reduce(40));
                                values[313] = Some(TermAction::Reduce(40));
                                values[314] = Some(TermAction::Reduce(40));
                                values[315] = Some(TermAction::Reduce(40));
                                values[316] = Some(TermAction::Reduce(40));
                                values[317] = Some(TermAction::Reduce(41));
                                values[320] = Some(TermAction::Reduce(41));
                                values[321] = Some(TermAction::Reduce(41));
                                values[324] = Some(TermAction::Reduce(41));
                                values[325] = Some(TermAction::Reduce(41));
                                values[326] = Some(TermAction::Reduce(41));
                                values[328] = Some(TermAction::Reduce(41));
                                values[329] = Some(TermAction::Reduce(41));
                                values[330] = Some(TermAction::Reduce(41));
                                values[331] = Some(TermAction::Reduce(41));
                                values[333] = Some(TermAction::Reduce(41));
                                values[334] = Some(TermAction::Reduce(41));
                                values[335] = Some(TermAction::Reduce(41));
                                values[336] = Some(TermAction::Reduce(41));
                                values[354] = Some(TermAction::Reduce(41));
                                values[355] = Some(TermAction::Reduce(41));
                                values[356] = Some(TermAction::Reduce(41));
                                values[357] = Some(TermAction::Reduce(41));
                                values[358] = Some(TermAction::Reduce(41));
                                values[359] = Some(TermAction::Reduce(41));
                                values[360] = Some(TermAction::Reduce(41));
                                values[361] = Some(TermAction::Reduce(41));
                                values[362] = Some(TermAction::Reduce(42));
                                values[365] = Some(TermAction::Reduce(42));
                                values[366] = Some(TermAction::Reduce(42));
                                values[369] = Some(TermAction::Reduce(42));
                                values[370] = Some(TermAction::Reduce(42));
                                values[371] = Some(TermAction::Reduce(42));
                                values[373] = Some(TermAction::Reduce(42));
                                values[374] = Some(TermAction::Reduce(42));
                                values[375] = Some(TermAction::Reduce(42));
                                values[376] = Some(TermAction::Reduce(42));
                                values[378] = Some(TermAction::Reduce(42));
                                values[379] = Some(TermAction::Reduce(42));
                                values[380] = Some(TermAction::Reduce(42));
                                values[381] = Some(TermAction::Reduce(42));
                                values[399] = Some(TermAction::Reduce(42));
                                values[400] = Some(TermAction::Reduce(42));
                                values[401] = Some(TermAction::Reduce(42));
                                values[402] = Some(TermAction::Reduce(42));
                                values[403] = Some(TermAction::Reduce(42));
                                values[404] = Some(TermAction::Reduce(42));
                                values[405] = Some(TermAction::Reduce(42));
                                values[406] = Some(TermAction::Reduce(42));
                                values[407] = Some(TermAction::Reduce(43));
                                values[410] = Some(TermAction::Reduce(43));
                                values[411] = Some(TermAction::Reduce(43));
                                values[414] = Some(TermAction::Reduce(43));
                                values[415] = Some(TermAction::Reduce(43));
                                values[416] = Some(TermAction::Reduce(43));
                                values[418] = Some(TermAction::Reduce(43));
                                values[419] = Some(TermAction::Reduce(43));
                                values[420] = Some(TermAction::Reduce(43));
                                values[421] = Some(TermAction::Reduce(43));
                                values[423] = Some(TermAction::Reduce(43));
                                values[424] = Some(TermAction::Reduce(43));
                                values[425] = Some(TermAction::Reduce(43));
                                values[426] = Some(TermAction::Reduce(43));
                                values[444] = Some(TermAction::Reduce(43));
                                values[445] = Some(TermAction::Reduce(43));
                                values[446] = Some(TermAction::Reduce(43));
                                values[447] = Some(TermAction::Reduce(43));
                                values[448] = Some(TermAction::Reduce(43));
                                values[449] = Some(TermAction::Reduce(43));
                                values[450] = Some(TermAction::Reduce(43));
                                values[451] = Some(TermAction::Reduce(43));
                                values[452] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, true)),
                                );
                                values[455] = Some(TermAction::Reduce(123));
                                values[459] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[460] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[463] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[464] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[465] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[466] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, true)),
                                );
                                values[469] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[470] = Some(TermAction::Reduce(123));
                                values[471] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[496] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, true)),
                                );
                                values[497] = Some(TermAction::Reduce(115));
                                values[503] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, true)),
                                );
                                values[508] = Some(TermAction::Reduce(115));
                                values[510] = Some(TermAction::Reduce(115));
                                values[517] = Some(TermAction::Reduce(115));
                                values[541] = Some(TermAction::Reduce(115));
                                values[542] = Some(TermAction::Reduce(114));
                                values[553] = Some(TermAction::Reduce(114));
                                values[555] = Some(TermAction::Reduce(114));
                                values[562] = Some(TermAction::Reduce(114));
                                values[586] = Some(TermAction::Reduce(114));
                                values[587] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, true)),
                                );
                                values[598] = Some(
                                    TermAction::Shift(ShiftTarget::new(25, true)),
                                );
                                values[600] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, true)),
                                );
                                values[607] = Some(TermAction::Reduce(119));
                                values[631] = Some(
                                    TermAction::Shift(ShiftTarget::new(33, true)),
                                );
                                values[632] = Some(TermAction::Reduce(15));
                                values[643] = Some(TermAction::Reduce(15));
                                values[645] = Some(TermAction::Reduce(15));
                                values[652] = Some(TermAction::Reduce(15));
                                values[675] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[676] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, true)),
                                );
                                values[720] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, true)),
                                );
                                values[721] = Some(TermAction::Reduce(16));
                                values[732] = Some(TermAction::Reduce(16));
                                values[734] = Some(TermAction::Reduce(16));
                                values[741] = Some(TermAction::Reduce(16));
                                values[742] = Some(TermAction::Reduce(17));
                                values[753] = Some(TermAction::Reduce(17));
                                values[755] = Some(TermAction::Reduce(17));
                                values[762] = Some(TermAction::Reduce(17));
                                values[763] = Some(TermAction::Reduce(21));
                                values[774] = Some(TermAction::Reduce(21));
                                values[776] = Some(TermAction::Reduce(21));
                                values[783] = Some(TermAction::Reduce(21));
                                values[806] = Some(
                                    TermAction::Shift(ShiftTarget::new(26, false)),
                                );
                                values[807] = Some(
                                    TermAction::Shift(ShiftTarget::new(27, true)),
                                );
                                values[840] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, true)),
                                );
                                values[841] = Some(TermAction::Reduce(22));
                                values[852] = Some(TermAction::Reduce(22));
                                values[854] = Some(TermAction::Reduce(22));
                                values[861] = Some(TermAction::Reduce(22));
                                values[862] = Some(TermAction::Reduce(23));
                                values[873] = Some(TermAction::Reduce(23));
                                values[875] = Some(TermAction::Reduce(23));
                                values[882] = Some(TermAction::Reduce(23));
                                values[883] = Some(TermAction::Reduce(18));
                                values[894] = Some(TermAction::Reduce(18));
                                values[896] = Some(TermAction::Reduce(18));
                                values[903] = Some(TermAction::Reduce(18));
                                values[926] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[927] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, true)),
                                );
                                values[958] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, true)),
                                );
                                values[959] = Some(TermAction::Reduce(19));
                                values[970] = Some(TermAction::Reduce(19));
                                values[972] = Some(TermAction::Reduce(19));
                                values[979] = Some(TermAction::Reduce(19));
                                values[980] = Some(TermAction::Reduce(20));
                                values[991] = Some(TermAction::Reduce(20));
                                values[993] = Some(TermAction::Reduce(20));
                                values[1000] = Some(TermAction::Reduce(20));
                                values[1001] = Some(
                                    TermAction::Shift(ShiftTarget::new(34, false)),
                                );
                                values[1002] = Some(TermAction::Reduce(25));
                                values[1005] = Some(TermAction::Reduce(25));
                                values[1006] = Some(TermAction::Reduce(25));
                                values[1009] = Some(TermAction::Reduce(25));
                                values[1010] = Some(TermAction::Reduce(25));
                                values[1011] = Some(TermAction::Reduce(25));
                                values[1013] = Some(TermAction::Reduce(25));
                                values[1014] = Some(TermAction::Reduce(25));
                                values[1015] = Some(TermAction::Reduce(25));
                                values[1016] = Some(TermAction::Reduce(25));
                                values[1018] = Some(TermAction::Reduce(25));
                                values[1019] = Some(TermAction::Reduce(25));
                                values[1020] = Some(TermAction::Reduce(25));
                                values[1021] = Some(TermAction::Reduce(25));
                                values[1039] = Some(TermAction::Reduce(25));
                                values[1040] = Some(TermAction::Reduce(25));
                                values[1041] = Some(TermAction::Reduce(25));
                                values[1042] = Some(TermAction::Reduce(25));
                                values[1043] = Some(TermAction::Reduce(25));
                                values[1044] = Some(TermAction::Reduce(25));
                                values[1045] = Some(TermAction::Reduce(25));
                                values[1046] = Some(TermAction::Reduce(25));
                                values[1047] = Some(TermAction::Reduce(116));
                                values[1058] = Some(TermAction::Reduce(116));
                                values[1060] = Some(TermAction::Reduce(116));
                                values[1067] = Some(TermAction::Reduce(116));
                                values[1068] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, true)),
                                );
                                values[1079] = Some(
                                    TermAction::Shift(ShiftTarget::new(25, true)),
                                );
                                values[1081] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, true)),
                                );
                                values[1088] = Some(TermAction::Reduce(118));
                                values[1089] = Some(TermAction::Reduce(117));
                                values[1100] = Some(TermAction::Reduce(117));
                                values[1102] = Some(TermAction::Reduce(117));
                                values[1109] = Some(TermAction::Reduce(117));
                                values[1110] = Some(
                                    TermAction::Shift(ShiftTarget::new(39, false)),
                                );
                                values[1111] = Some(TermAction::Reduce(24));
                                values[1114] = Some(TermAction::Reduce(24));
                                values[1115] = Some(TermAction::Reduce(24));
                                values[1118] = Some(TermAction::Reduce(24));
                                values[1119] = Some(TermAction::Reduce(24));
                                values[1120] = Some(TermAction::Reduce(24));
                                values[1122] = Some(TermAction::Reduce(24));
                                values[1123] = Some(TermAction::Reduce(24));
                                values[1124] = Some(TermAction::Reduce(24));
                                values[1125] = Some(TermAction::Reduce(24));
                                values[1127] = Some(TermAction::Reduce(24));
                                values[1128] = Some(TermAction::Reduce(24));
                                values[1129] = Some(TermAction::Reduce(24));
                                values[1130] = Some(TermAction::Reduce(24));
                                values[1148] = Some(TermAction::Reduce(24));
                                values[1149] = Some(TermAction::Reduce(24));
                                values[1150] = Some(TermAction::Reduce(24));
                                values[1151] = Some(TermAction::Reduce(24));
                                values[1152] = Some(TermAction::Reduce(24));
                                values[1153] = Some(TermAction::Reduce(24));
                                values[1154] = Some(TermAction::Reduce(24));
                                values[1155] = Some(TermAction::Reduce(24));
                                values[1156] = Some(TermAction::Reduce(37));
                                values[1159] = Some(TermAction::Reduce(37));
                                values[1160] = Some(TermAction::Reduce(37));
                                values[1163] = Some(TermAction::Reduce(37));
                                values[1164] = Some(TermAction::Reduce(37));
                                values[1165] = Some(TermAction::Reduce(37));
                                values[1167] = Some(TermAction::Reduce(37));
                                values[1168] = Some(TermAction::Reduce(37));
                                values[1169] = Some(TermAction::Reduce(37));
                                values[1170] = Some(TermAction::Reduce(37));
                                values[1172] = Some(TermAction::Reduce(37));
                                values[1173] = Some(TermAction::Reduce(37));
                                values[1174] = Some(TermAction::Reduce(37));
                                values[1175] = Some(TermAction::Reduce(37));
                                values[1193] = Some(TermAction::Reduce(37));
                                values[1194] = Some(TermAction::Reduce(37));
                                values[1195] = Some(TermAction::Reduce(37));
                                values[1196] = Some(TermAction::Reduce(37));
                                values[1197] = Some(TermAction::Reduce(37));
                                values[1198] = Some(TermAction::Reduce(37));
                                values[1199] = Some(TermAction::Reduce(37));
                                values[1200] = Some(TermAction::Reduce(37));
                                values[1201] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, false)),
                                );
                                values[1230] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, true)),
                                );
                                values[1231] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1232] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1233] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1234] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, true)),
                                );
                                values[1235] = Some(
                                    TermAction::Shift(ShiftTarget::new(55, false)),
                                );
                                values[1236] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, true)),
                                );
                                values[1243] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1244] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[1247] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1248] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1249] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1250] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, true)),
                                );
                                values[1253] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1255] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[1256] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1257] = Some(TermAction::Reduce(39));
                                values[1260] = Some(TermAction::Reduce(39));
                                values[1261] = Some(TermAction::Reduce(39));
                                values[1264] = Some(TermAction::Reduce(39));
                                values[1265] = Some(TermAction::Reduce(39));
                                values[1266] = Some(TermAction::Reduce(39));
                                values[1268] = Some(TermAction::Reduce(39));
                                values[1269] = Some(TermAction::Reduce(39));
                                values[1270] = Some(TermAction::Reduce(39));
                                values[1271] = Some(TermAction::Reduce(39));
                                values[1273] = Some(TermAction::Reduce(39));
                                values[1274] = Some(TermAction::Reduce(39));
                                values[1275] = Some(TermAction::Reduce(39));
                                values[1276] = Some(TermAction::Reduce(39));
                                values[1294] = Some(TermAction::Reduce(39));
                                values[1295] = Some(TermAction::Reduce(39));
                                values[1296] = Some(TermAction::Reduce(39));
                                values[1297] = Some(TermAction::Reduce(39));
                                values[1298] = Some(TermAction::Reduce(39));
                                values[1299] = Some(TermAction::Reduce(39));
                                values[1300] = Some(TermAction::Reduce(39));
                                values[1301] = Some(TermAction::Reduce(39));
                                values[1302] = Some(TermAction::Reduce(120));
                                values[1305] = Some(TermAction::Reduce(120));
                                values[1309] = Some(TermAction::Reduce(120));
                                values[1310] = Some(TermAction::Reduce(120));
                                values[1313] = Some(TermAction::Reduce(120));
                                values[1314] = Some(TermAction::Reduce(120));
                                values[1315] = Some(TermAction::Reduce(120));
                                values[1316] = Some(TermAction::Reduce(120));
                                values[1319] = Some(TermAction::Reduce(120));
                                values[1320] = Some(TermAction::Reduce(120));
                                values[1321] = Some(TermAction::Reduce(120));
                                values[1340] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, true)),
                                );
                                values[1341] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1342] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1343] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1344] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, true)),
                                );
                                values[1345] = Some(
                                    TermAction::Shift(ShiftTarget::new(55, false)),
                                );
                                values[1346] = Some(TermAction::Reduce(30));
                                values[1349] = Some(TermAction::Reduce(30));
                                values[1350] = Some(TermAction::Reduce(30));
                                values[1353] = Some(TermAction::Reduce(30));
                                values[1354] = Some(TermAction::Reduce(30));
                                values[1355] = Some(TermAction::Reduce(30));
                                values[1357] = Some(TermAction::Reduce(30));
                                values[1358] = Some(TermAction::Reduce(30));
                                values[1359] = Some(TermAction::Reduce(30));
                                values[1360] = Some(TermAction::Reduce(30));
                                values[1362] = Some(TermAction::Reduce(30));
                                values[1363] = Some(TermAction::Reduce(30));
                                values[1364] = Some(TermAction::Reduce(30));
                                values[1365] = Some(TermAction::Reduce(30));
                                values[1383] = Some(TermAction::Reduce(30));
                                values[1384] = Some(TermAction::Reduce(30));
                                values[1385] = Some(TermAction::Reduce(30));
                                values[1386] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1387] = Some(TermAction::Reduce(30));
                                values[1388] = Some(TermAction::Reduce(30));
                                values[1389] = Some(TermAction::Reduce(30));
                                values[1390] = Some(TermAction::Reduce(30));
                                values[1391] = Some(TermAction::Reduce(31));
                                values[1394] = Some(TermAction::Reduce(31));
                                values[1395] = Some(TermAction::Reduce(31));
                                values[1398] = Some(TermAction::Reduce(31));
                                values[1399] = Some(TermAction::Reduce(31));
                                values[1400] = Some(TermAction::Reduce(31));
                                values[1402] = Some(TermAction::Reduce(31));
                                values[1403] = Some(TermAction::Reduce(31));
                                values[1404] = Some(TermAction::Reduce(31));
                                values[1405] = Some(TermAction::Reduce(31));
                                values[1407] = Some(TermAction::Reduce(31));
                                values[1408] = Some(TermAction::Reduce(31));
                                values[1409] = Some(TermAction::Reduce(31));
                                values[1410] = Some(TermAction::Reduce(31));
                                values[1428] = Some(TermAction::Reduce(31));
                                values[1429] = Some(TermAction::Reduce(31));
                                values[1430] = Some(TermAction::Reduce(31));
                                values[1431] = Some(TermAction::Reduce(31));
                                values[1432] = Some(TermAction::Reduce(31));
                                values[1433] = Some(TermAction::Reduce(31));
                                values[1434] = Some(TermAction::Reduce(31));
                                values[1435] = Some(TermAction::Reduce(31));
                                values[1436] = Some(TermAction::Reduce(32));
                                values[1439] = Some(TermAction::Reduce(32));
                                values[1440] = Some(TermAction::Reduce(32));
                                values[1443] = Some(TermAction::Reduce(32));
                                values[1444] = Some(TermAction::Reduce(32));
                                values[1445] = Some(TermAction::Reduce(32));
                                values[1447] = Some(TermAction::Reduce(32));
                                values[1448] = Some(TermAction::Reduce(32));
                                values[1449] = Some(TermAction::Reduce(32));
                                values[1450] = Some(TermAction::Reduce(32));
                                values[1452] = Some(TermAction::Reduce(32));
                                values[1453] = Some(TermAction::Reduce(32));
                                values[1454] = Some(TermAction::Reduce(32));
                                values[1455] = Some(TermAction::Reduce(32));
                                values[1473] = Some(TermAction::Reduce(32));
                                values[1474] = Some(TermAction::Reduce(32));
                                values[1475] = Some(TermAction::Reduce(32));
                                values[1476] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1477] = Some(TermAction::Reduce(32));
                                values[1478] = Some(TermAction::Reduce(32));
                                values[1479] = Some(TermAction::Reduce(32));
                                values[1480] = Some(TermAction::Reduce(32));
                                values[1481] = Some(TermAction::Reduce(33));
                                values[1484] = Some(TermAction::Reduce(33));
                                values[1485] = Some(TermAction::Reduce(33));
                                values[1488] = Some(TermAction::Reduce(33));
                                values[1489] = Some(TermAction::Reduce(33));
                                values[1490] = Some(TermAction::Reduce(33));
                                values[1492] = Some(TermAction::Reduce(33));
                                values[1493] = Some(TermAction::Reduce(33));
                                values[1494] = Some(TermAction::Reduce(33));
                                values[1495] = Some(TermAction::Reduce(33));
                                values[1497] = Some(TermAction::Reduce(33));
                                values[1498] = Some(TermAction::Reduce(33));
                                values[1499] = Some(TermAction::Reduce(33));
                                values[1500] = Some(TermAction::Reduce(33));
                                values[1518] = Some(TermAction::Reduce(33));
                                values[1519] = Some(TermAction::Reduce(33));
                                values[1520] = Some(TermAction::Reduce(33));
                                values[1521] = Some(TermAction::Reduce(33));
                                values[1522] = Some(TermAction::Reduce(33));
                                values[1523] = Some(TermAction::Reduce(33));
                                values[1524] = Some(TermAction::Reduce(33));
                                values[1525] = Some(TermAction::Reduce(33));
                                values[1526] = Some(TermAction::Reduce(34));
                                values[1529] = Some(TermAction::Reduce(34));
                                values[1530] = Some(TermAction::Reduce(34));
                                values[1533] = Some(TermAction::Reduce(34));
                                values[1534] = Some(TermAction::Reduce(34));
                                values[1535] = Some(TermAction::Reduce(34));
                                values[1537] = Some(TermAction::Reduce(34));
                                values[1538] = Some(TermAction::Reduce(34));
                                values[1539] = Some(TermAction::Reduce(34));
                                values[1540] = Some(TermAction::Reduce(34));
                                values[1542] = Some(TermAction::Reduce(34));
                                values[1543] = Some(TermAction::Reduce(34));
                                values[1544] = Some(TermAction::Reduce(34));
                                values[1545] = Some(TermAction::Reduce(34));
                                values[1563] = Some(TermAction::Reduce(34));
                                values[1564] = Some(TermAction::Reduce(34));
                                values[1565] = Some(TermAction::Reduce(34));
                                values[1566] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1567] = Some(TermAction::Reduce(34));
                                values[1568] = Some(TermAction::Reduce(34));
                                values[1569] = Some(TermAction::Reduce(34));
                                values[1570] = Some(TermAction::Reduce(34));
                                values[1571] = Some(TermAction::Reduce(35));
                                values[1574] = Some(TermAction::Reduce(35));
                                values[1575] = Some(TermAction::Reduce(35));
                                values[1578] = Some(TermAction::Reduce(35));
                                values[1579] = Some(TermAction::Reduce(35));
                                values[1580] = Some(TermAction::Reduce(35));
                                values[1582] = Some(TermAction::Reduce(35));
                                values[1583] = Some(TermAction::Reduce(35));
                                values[1584] = Some(TermAction::Reduce(35));
                                values[1585] = Some(TermAction::Reduce(35));
                                values[1587] = Some(TermAction::Reduce(35));
                                values[1588] = Some(TermAction::Reduce(35));
                                values[1589] = Some(TermAction::Reduce(35));
                                values[1590] = Some(TermAction::Reduce(35));
                                values[1608] = Some(TermAction::Reduce(35));
                                values[1609] = Some(TermAction::Reduce(35));
                                values[1610] = Some(TermAction::Reduce(35));
                                values[1611] = Some(TermAction::Reduce(35));
                                values[1612] = Some(TermAction::Reduce(35));
                                values[1613] = Some(TermAction::Reduce(35));
                                values[1614] = Some(TermAction::Reduce(35));
                                values[1615] = Some(TermAction::Reduce(35));
                                values[1616] = Some(TermAction::Reduce(36));
                                values[1619] = Some(TermAction::Reduce(36));
                                values[1620] = Some(TermAction::Reduce(36));
                                values[1623] = Some(TermAction::Reduce(36));
                                values[1624] = Some(TermAction::Reduce(36));
                                values[1625] = Some(TermAction::Reduce(36));
                                values[1627] = Some(TermAction::Reduce(36));
                                values[1628] = Some(TermAction::Reduce(36));
                                values[1629] = Some(TermAction::Reduce(36));
                                values[1630] = Some(TermAction::Reduce(36));
                                values[1632] = Some(TermAction::Reduce(36));
                                values[1633] = Some(TermAction::Reduce(36));
                                values[1634] = Some(TermAction::Reduce(36));
                                values[1635] = Some(TermAction::Reduce(36));
                                values[1653] = Some(TermAction::Reduce(36));
                                values[1654] = Some(TermAction::Reduce(36));
                                values[1655] = Some(TermAction::Reduce(36));
                                values[1656] = Some(TermAction::Reduce(36));
                                values[1657] = Some(TermAction::Reduce(36));
                                values[1658] = Some(TermAction::Reduce(36));
                                values[1659] = Some(TermAction::Reduce(36));
                                values[1660] = Some(TermAction::Reduce(36));
                                values[1661] = Some(TermAction::Reduce(28));
                                values[1664] = Some(TermAction::Reduce(28));
                                values[1665] = Some(TermAction::Reduce(28));
                                values[1668] = Some(TermAction::Reduce(28));
                                values[1669] = Some(TermAction::Reduce(28));
                                values[1670] = Some(TermAction::Reduce(28));
                                values[1672] = Some(TermAction::Reduce(28));
                                values[1673] = Some(TermAction::Reduce(28));
                                values[1674] = Some(TermAction::Reduce(28));
                                values[1675] = Some(TermAction::Reduce(28));
                                values[1677] = Some(TermAction::Reduce(28));
                                values[1678] = Some(TermAction::Reduce(28));
                                values[1679] = Some(TermAction::Reduce(28));
                                values[1680] = Some(TermAction::Reduce(28));
                                values[1698] = Some(TermAction::Reduce(28));
                                values[1699] = Some(TermAction::Reduce(28));
                                values[1700] = Some(TermAction::Reduce(28));
                                values[1701] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1702] = Some(TermAction::Reduce(28));
                                values[1703] = Some(TermAction::Reduce(28));
                                values[1704] = Some(TermAction::Reduce(28));
                                values[1705] = Some(TermAction::Reduce(28));
                                values[1706] = Some(TermAction::Reduce(29));
                                values[1709] = Some(TermAction::Reduce(29));
                                values[1710] = Some(TermAction::Reduce(29));
                                values[1713] = Some(TermAction::Reduce(29));
                                values[1714] = Some(TermAction::Reduce(29));
                                values[1715] = Some(TermAction::Reduce(29));
                                values[1717] = Some(TermAction::Reduce(29));
                                values[1718] = Some(TermAction::Reduce(29));
                                values[1719] = Some(TermAction::Reduce(29));
                                values[1720] = Some(TermAction::Reduce(29));
                                values[1722] = Some(TermAction::Reduce(29));
                                values[1723] = Some(TermAction::Reduce(29));
                                values[1724] = Some(TermAction::Reduce(29));
                                values[1725] = Some(TermAction::Reduce(29));
                                values[1743] = Some(TermAction::Reduce(29));
                                values[1744] = Some(TermAction::Reduce(29));
                                values[1745] = Some(TermAction::Reduce(29));
                                values[1746] = Some(TermAction::Reduce(29));
                                values[1747] = Some(TermAction::Reduce(29));
                                values[1748] = Some(TermAction::Reduce(29));
                                values[1749] = Some(TermAction::Reduce(29));
                                values[1750] = Some(TermAction::Reduce(29));
                                values[1751] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, true)),
                                );
                                values[1758] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1759] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[1762] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1763] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1764] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1765] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, true)),
                                );
                                values[1768] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1770] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[1771] = Some(TermAction::Reduce(44));
                                values[1774] = Some(TermAction::Reduce(44));
                                values[1775] = Some(TermAction::Reduce(44));
                                values[1778] = Some(TermAction::Reduce(44));
                                values[1779] = Some(TermAction::Reduce(44));
                                values[1780] = Some(TermAction::Reduce(44));
                                values[1782] = Some(TermAction::Reduce(44));
                                values[1783] = Some(TermAction::Reduce(44));
                                values[1784] = Some(TermAction::Reduce(44));
                                values[1785] = Some(TermAction::Reduce(44));
                                values[1787] = Some(TermAction::Reduce(44));
                                values[1788] = Some(TermAction::Reduce(44));
                                values[1789] = Some(TermAction::Reduce(44));
                                values[1790] = Some(TermAction::Reduce(44));
                                values[1808] = Some(TermAction::Reduce(44));
                                values[1809] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, true)),
                                );
                                values[1810] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1811] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1812] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1813] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, true)),
                                );
                                values[1814] = Some(TermAction::Reduce(44));
                                values[1815] = Some(TermAction::Reduce(44));
                                values[1816] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, true)),
                                );
                                values[1819] = Some(TermAction::Reduce(122));
                                values[1823] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1824] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[1827] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1828] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1829] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1830] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, true)),
                                );
                                values[1833] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1834] = Some(TermAction::Reduce(122));
                                values[1835] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[1836] = Some(TermAction::Reduce(121));
                                values[1839] = Some(TermAction::Reduce(121));
                                values[1843] = Some(TermAction::Reduce(121));
                                values[1844] = Some(TermAction::Reduce(121));
                                values[1847] = Some(TermAction::Reduce(121));
                                values[1848] = Some(TermAction::Reduce(121));
                                values[1849] = Some(TermAction::Reduce(121));
                                values[1850] = Some(TermAction::Reduce(121));
                                values[1853] = Some(TermAction::Reduce(121));
                                values[1854] = Some(TermAction::Reduce(121));
                                values[1855] = Some(TermAction::Reduce(121));
                                values[1874] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, true)),
                                );
                                values[1875] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1876] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1877] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1878] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, true)),
                                );
                                values[1879] = Some(
                                    TermAction::Shift(ShiftTarget::new(55, false)),
                                );
                                values[1880] = Some(TermAction::Reduce(124));
                                values[1895] = Some(TermAction::Reduce(124));
                                values[1896] = Some(
                                    TermAction::Shift(ShiftTarget::new(61, false)),
                                );
                                values[1911] = Some(TermAction::Reduce(126));
                                values[1912] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, true)),
                                );
                                values[1915] = Some(TermAction::Reduce(123));
                                values[1919] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1920] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[1923] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1924] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1925] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1926] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, true)),
                                );
                                values[1929] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1930] = Some(TermAction::Reduce(123));
                                values[1931] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[1932] = Some(TermAction::Reduce(125));
                                values[1947] = Some(TermAction::Reduce(125));
                                values[1948] = Some(
                                    TermAction::Shift(ShiftTarget::new(64, false)),
                                );
                                values[1949] = Some(TermAction::Reduce(38));
                                values[1952] = Some(TermAction::Reduce(38));
                                values[1953] = Some(TermAction::Reduce(38));
                                values[1956] = Some(TermAction::Reduce(38));
                                values[1957] = Some(TermAction::Reduce(38));
                                values[1958] = Some(TermAction::Reduce(38));
                                values[1960] = Some(TermAction::Reduce(38));
                                values[1961] = Some(TermAction::Reduce(38));
                                values[1962] = Some(TermAction::Reduce(38));
                                values[1963] = Some(TermAction::Reduce(38));
                                values[1965] = Some(TermAction::Reduce(38));
                                values[1966] = Some(TermAction::Reduce(38));
                                values[1967] = Some(TermAction::Reduce(38));
                                values[1968] = Some(TermAction::Reduce(38));
                                values[1986] = Some(TermAction::Reduce(38));
                                values[1987] = Some(TermAction::Reduce(38));
                                values[1988] = Some(TermAction::Reduce(38));
                                values[1989] = Some(TermAction::Reduce(38));
                                values[1990] = Some(TermAction::Reduce(38));
                                values[1991] = Some(TermAction::Reduce(38));
                                values[1992] = Some(TermAction::Reduce(38));
                                values[1993] = Some(TermAction::Reduce(38));
                                values[1994] = Some(
                                    TermAction::Shift(ShiftTarget::new(66, false)),
                                );
                                values[2003] = Some(TermAction::Reduce(128));
                                values[2023] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, true)),
                                );
                                values[2024] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[2025] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[2026] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[2027] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, true)),
                                );
                                values[2028] = Some(
                                    TermAction::Shift(ShiftTarget::new(55, false)),
                                );
                                values[2029] = Some(
                                    TermAction::Shift(ShiftTarget::new(78, true)),
                                );
                                values[2030] = Some(
                                    TermAction::Shift(ShiftTarget::new(67, true)),
                                );
                                values[2048] = Some(TermAction::Reduce(127));
                                values[2068] = Some(
                                    TermAction::Shift(ShiftTarget::new(68, false)),
                                );
                                values[2069] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[2074] = Some(
                                    TermAction::Shift(ShiftTarget::new(72, true)),
                                );
                                values[2075] = Some(TermAction::Reduce(55));
                                values[2076] = Some(TermAction::Reduce(130));
                                values[2085] = Some(TermAction::Reduce(130));
                                values[2107] = Some(
                                    TermAction::ShiftFold(0u16.to_le_bytes()),
                                );
                                values[2108] = Some(TermAction::Reduce(53));
                                values[2117] = Some(TermAction::Reduce(53));
                                values[2118] = Some(TermAction::Reduce(130));
                                values[2127] = Some(TermAction::Reduce(130));
                                values[2149] = Some(
                                    TermAction::ShiftFold(1u16.to_le_bytes()),
                                );
                                values[2150] = Some(TermAction::Reduce(54));
                                values[2159] = Some(TermAction::Reduce(54));
                                values[2160] = Some(TermAction::Reduce(51));
                                values[2161] = Some(
                                    TermAction::Shift(ShiftTarget::new(74, false)),
                                );
                                values[2170] = Some(TermAction::Reduce(48));
                                values[2171] = Some(
                                    TermAction::Shift(ShiftTarget::new(67, true)),
                                );
                                values[2215] = Some(
                                    TermAction::Shift(ShiftTarget::new(75, true)),
                                );
                                values[2216] = Some(TermAction::Reduce(52));
                                values[2217] = Some(TermAction::Reduce(49));
                                values[2218] = Some(TermAction::Reduce(47));
                                values[2219] = Some(TermAction::Reduce(50));
                                values[2220] = Some(
                                    TermAction::Shift(ShiftTarget::new(80, false)),
                                );
                                values[2221] = Some(TermAction::Reduce(45));
                                values[2224] = Some(TermAction::Reduce(45));
                                values[2225] = Some(TermAction::Reduce(45));
                                values[2228] = Some(TermAction::Reduce(45));
                                values[2229] = Some(TermAction::Reduce(45));
                                values[2230] = Some(TermAction::Reduce(45));
                                values[2232] = Some(TermAction::Reduce(45));
                                values[2233] = Some(TermAction::Reduce(45));
                                values[2234] = Some(TermAction::Reduce(45));
                                values[2235] = Some(TermAction::Reduce(45));
                                values[2237] = Some(TermAction::Reduce(45));
                                values[2238] = Some(TermAction::Reduce(45));
                                values[2239] = Some(TermAction::Reduce(45));
                                values[2240] = Some(TermAction::Reduce(45));
                                values[2258] = Some(TermAction::Reduce(45));
                                values[2259] = Some(TermAction::Reduce(45));
                                values[2260] = Some(TermAction::Reduce(45));
                                values[2261] = Some(TermAction::Reduce(45));
                                values[2262] = Some(TermAction::Reduce(45));
                                values[2263] = Some(TermAction::Reduce(45));
                                values[2264] = Some(TermAction::Reduce(45));
                                values[2265] = Some(TermAction::Reduce(45));
                                values[2266] = Some(TermAction::Reduce(46));
                                values[2267] = Some(TermAction::Reduce(14));
                                values[2270] = Some(TermAction::Reduce(14));
                                values[2271] = Some(TermAction::Reduce(14));
                                values[2274] = Some(TermAction::Reduce(14));
                                values[2275] = Some(TermAction::Reduce(14));
                                values[2278] = Some(TermAction::Reduce(14));
                                values[2279] = Some(TermAction::Reduce(14));
                                values[2280] = Some(TermAction::Reduce(14));
                                values[2281] = Some(TermAction::Reduce(14));
                                values[2283] = Some(TermAction::Reduce(14));
                                values[2284] = Some(TermAction::Reduce(14));
                                values[2286] = Some(TermAction::Reduce(14));
                                values[2304] = Some(TermAction::Reduce(14));
                                values[2311] = Some(TermAction::Reduce(14));
                                values[2312] = Some(TermAction::Reduce(13));
                                values[2315] = Some(TermAction::Reduce(13));
                                values[2316] = Some(TermAction::Reduce(13));
                                values[2319] = Some(TermAction::Reduce(13));
                                values[2320] = Some(TermAction::Reduce(13));
                                values[2323] = Some(TermAction::Reduce(13));
                                values[2324] = Some(TermAction::Reduce(13));
                                values[2325] = Some(TermAction::Reduce(13));
                                values[2326] = Some(TermAction::Reduce(13));
                                values[2328] = Some(TermAction::Reduce(13));
                                values[2329] = Some(TermAction::Reduce(13));
                                values[2331] = Some(TermAction::Reduce(13));
                                values[2349] = Some(TermAction::Reduce(13));
                                values[2350] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, true)),
                                );
                                values[2351] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[2352] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[2353] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[2354] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, true)),
                                );
                                values[2355] = Some(
                                    TermAction::Shift(ShiftTarget::new(55, false)),
                                );
                                values[2356] = Some(TermAction::Reduce(13));
                                values[2357] = Some(
                                    TermAction::Shift(ShiftTarget::new(85, false)),
                                );
                                values[2391] = Some(
                                    TermAction::Shift(ShiftTarget::new(110, false)),
                                );
                                values[2398] = Some(
                                    TermAction::Shift(ShiftTarget::new(111, true)),
                                );
                                values[2399] = Some(
                                    TermAction::Shift(ShiftTarget::new(7, true)),
                                );
                                values[2402] = Some(TermAction::Reduce(109));
                                values[2403] = Some(TermAction::Reduce(109));
                                values[2406] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[2407] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[2410] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[2411] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[2412] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[2413] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, true)),
                                );
                                values[2415] = Some(TermAction::Reduce(109));
                                values[2416] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[2418] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2436] = Some(TermAction::Reduce(109));
                                values[2443] = Some(TermAction::Reduce(109));
                                values[2444] = Some(TermAction::Reduce(4));
                                values[2478] = Some(TermAction::Reduce(4));
                                values[2485] = Some(TermAction::Reduce(4));
                                values[2486] = Some(TermAction::Reduce(106));
                                values[2489] = Some(TermAction::Reduce(106));
                                values[2490] = Some(TermAction::Reduce(106));
                                values[2493] = Some(TermAction::Reduce(106));
                                values[2494] = Some(TermAction::Reduce(106));
                                values[2497] = Some(TermAction::Reduce(106));
                                values[2498] = Some(TermAction::Reduce(106));
                                values[2499] = Some(TermAction::Reduce(106));
                                values[2500] = Some(TermAction::Reduce(106));
                                values[2502] = Some(TermAction::Reduce(106));
                                values[2503] = Some(TermAction::Reduce(106));
                                values[2505] = Some(TermAction::Reduce(106));
                                values[2523] = Some(TermAction::Reduce(106));
                                values[2530] = Some(TermAction::Reduce(106));
                                values[2531] = Some(TermAction::Reduce(12));
                                values[2534] = Some(TermAction::Reduce(12));
                                values[2535] = Some(TermAction::Reduce(12));
                                values[2538] = Some(TermAction::Reduce(12));
                                values[2539] = Some(TermAction::Reduce(12));
                                values[2542] = Some(TermAction::Reduce(12));
                                values[2543] = Some(TermAction::Reduce(12));
                                values[2544] = Some(TermAction::Reduce(12));
                                values[2545] = Some(TermAction::Reduce(12));
                                values[2547] = Some(TermAction::Reduce(12));
                                values[2548] = Some(TermAction::Reduce(12));
                                values[2550] = Some(TermAction::Reduce(12));
                                values[2568] = Some(TermAction::Reduce(12));
                                values[2569] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, true)),
                                );
                                values[2570] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[2571] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[2572] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[2573] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, true)),
                                );
                                values[2574] = Some(
                                    TermAction::Shift(ShiftTarget::new(55, false)),
                                );
                                values[2575] = Some(TermAction::Reduce(12));
                                values[2576] = Some(
                                    TermAction::Shift(ShiftTarget::new(7, true)),
                                );
                                values[2579] = Some(TermAction::Reduce(108));
                                values[2580] = Some(TermAction::Reduce(108));
                                values[2583] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[2584] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[2587] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[2588] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[2589] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[2590] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, true)),
                                );
                                values[2592] = Some(TermAction::Reduce(108));
                                values[2593] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[2595] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2613] = Some(TermAction::Reduce(108));
                                values[2620] = Some(TermAction::Reduce(108));
                                values[2621] = Some(TermAction::Reduce(107));
                                values[2624] = Some(TermAction::Reduce(107));
                                values[2625] = Some(TermAction::Reduce(107));
                                values[2628] = Some(TermAction::Reduce(107));
                                values[2629] = Some(TermAction::Reduce(107));
                                values[2632] = Some(TermAction::Reduce(107));
                                values[2633] = Some(TermAction::Reduce(107));
                                values[2634] = Some(TermAction::Reduce(107));
                                values[2635] = Some(TermAction::Reduce(107));
                                values[2637] = Some(TermAction::Reduce(107));
                                values[2638] = Some(TermAction::Reduce(107));
                                values[2640] = Some(TermAction::Reduce(107));
                                values[2658] = Some(TermAction::Reduce(107));
                                values[2665] = Some(TermAction::Reduce(107));
                                values[2666] = Some(TermAction::Reduce(113));
                                values[2667] = Some(
                                    TermAction::Shift(ShiftTarget::new(92, false)),
                                );
                                values[2679] = Some(TermAction::Reduce(113));
                                values[2700] = Some(TermAction::Reduce(113));
                                values[2707] = Some(TermAction::Reduce(113));
                                values[2708] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, false)),
                                );
                                values[2711] = Some(
                                    TermAction::Shift(ShiftTarget::new(99, false)),
                                );
                                values[2722] = Some(
                                    TermAction::Shift(ShiftTarget::new(102, true)),
                                );
                                values[2723] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[2734] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[2736] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, true)),
                                );
                                values[2767] = Some(
                                    TermAction::Shift(ShiftTarget::new(97, true)),
                                );
                                values[2768] = Some(TermAction::Reduce(59));
                                values[2771] = Some(TermAction::Reduce(59));
                                values[2772] = Some(TermAction::Reduce(59));
                                values[2779] = Some(TermAction::Reduce(59));
                                values[2781] = Some(TermAction::Reduce(59));
                                values[2784] = Some(TermAction::Reduce(59));
                                values[2805] = Some(TermAction::Reduce(59));
                                values[2812] = Some(TermAction::Reduce(59));
                                values[2813] = Some(TermAction::Reduce(60));
                                values[2816] = Some(TermAction::Reduce(60));
                                values[2817] = Some(TermAction::Reduce(60));
                                values[2824] = Some(TermAction::Reduce(60));
                                values[2826] = Some(TermAction::Reduce(60));
                                values[2829] = Some(TermAction::Reduce(60));
                                values[2850] = Some(TermAction::Reduce(60));
                                values[2857] = Some(TermAction::Reduce(60));
                                values[2858] = Some(TermAction::Reduce(61));
                                values[2861] = Some(TermAction::Reduce(61));
                                values[2862] = Some(TermAction::Reduce(61));
                                values[2869] = Some(TermAction::Reduce(61));
                                values[2871] = Some(TermAction::Reduce(61));
                                values[2874] = Some(TermAction::Reduce(61));
                                values[2895] = Some(TermAction::Reduce(61));
                                values[2902] = Some(TermAction::Reduce(61));
                                values[2903] = Some(TermAction::Reduce(8));
                                values[2904] = Some(TermAction::Reduce(8));
                                values[2916] = Some(TermAction::Reduce(8));
                                values[2937] = Some(TermAction::Reduce(8));
                                values[2944] = Some(TermAction::Reduce(8));
                                values[2945] = Some(TermAction::Reduce(7));
                                values[2946] = Some(TermAction::Reduce(7));
                                values[2958] = Some(TermAction::Reduce(7));
                                values[2979] = Some(TermAction::Reduce(7));
                                values[2986] = Some(TermAction::Reduce(7));
                                values[2987] = Some(
                                    TermAction::Shift(ShiftTarget::new(100, true)),
                                );
                                values[3021] = Some(
                                    TermAction::Shift(ShiftTarget::new(101, true)),
                                );
                                values[3022] = Some(TermAction::Reduce(9));
                                values[3023] = Some(TermAction::Reduce(9));
                                values[3035] = Some(TermAction::Reduce(9));
                                values[3056] = Some(TermAction::Reduce(9));
                                values[3063] = Some(TermAction::Reduce(9));
                                values[3064] = Some(TermAction::Reduce(10));
                                values[3065] = Some(TermAction::Reduce(10));
                                values[3077] = Some(TermAction::Reduce(10));
                                values[3098] = Some(TermAction::Reduce(10));
                                values[3105] = Some(TermAction::Reduce(10));
                                values[3106] = Some(TermAction::Reduce(11));
                                values[3107] = Some(TermAction::Reduce(11));
                                values[3119] = Some(TermAction::Reduce(11));
                                values[3140] = Some(TermAction::Reduce(11));
                                values[3147] = Some(TermAction::Reduce(11));
                                values[3148] = Some(TermAction::Reduce(110));
                                values[3149] = Some(TermAction::Reduce(110));
                                values[3161] = Some(TermAction::Reduce(110));
                                values[3182] = Some(TermAction::Reduce(110));
                                values[3189] = Some(TermAction::Reduce(110));
                                values[3190] = Some(TermAction::Reduce(112));
                                values[3191] = Some(
                                    TermAction::Shift(ShiftTarget::new(92, false)),
                                );
                                values[3203] = Some(TermAction::Reduce(112));
                                values[3224] = Some(TermAction::Reduce(112));
                                values[3231] = Some(TermAction::Reduce(112));
                                values[3232] = Some(TermAction::Reduce(111));
                                values[3233] = Some(TermAction::Reduce(111));
                                values[3245] = Some(TermAction::Reduce(111));
                                values[3266] = Some(TermAction::Reduce(111));
                                values[3273] = Some(TermAction::Reduce(111));
                                values[3274] = Some(TermAction::Reduce(58));
                                values[3287] = Some(
                                    TermAction::Shift(ShiftTarget::new(107, true)),
                                );
                                values[3308] = Some(TermAction::Reduce(58));
                                values[3315] = Some(
                                    TermAction::Shift(ShiftTarget::new(108, true)),
                                );
                                values[3316] = Some(TermAction::Reduce(56));
                                values[3350] = Some(TermAction::Reduce(56));
                                values[3357] = Some(TermAction::Reduce(56));
                                values[3358] = Some(TermAction::Reduce(57));
                                values[3392] = Some(TermAction::Reduce(57));
                                values[3399] = Some(TermAction::Reduce(57));
                                values[3400] = Some(TermAction::Reduce(6));
                                values[3434] = Some(TermAction::Reduce(6));
                                values[3441] = Some(TermAction::Reduce(6));
                                values[3442] = Some(TermAction::Reduce(0));
                                values[3446] = Some(TermAction::Reduce(0));
                                values[3487] = Some(TermAction::Reduce(0));
                                values[3488] = Some(
                                    TermAction::Shift(ShiftTarget::new(112, false)),
                                );
                                values[3489] = Some(TermAction::Reduce(1));
                                values[3493] = Some(TermAction::Reduce(1));
                                values[3534] = Some(TermAction::Reduce(1));
                                values[3535] = Some(TermAction::Reduce(5));
                                values[3569] = Some(TermAction::Reduce(5));
                                values[3576] = Some(TermAction::Reduce(5));
                                values[3577] = Some(
                                    TermAction::Shift(ShiftTarget::new(115, true)),
                                );
                                values[3598] = Some(
                                    TermAction::Shift(ShiftTarget::new(117, false)),
                                );
                                values[3599] = Some(
                                    TermAction::Shift(ShiftTarget::new(125, false)),
                                );
                                values[3600] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, false)),
                                );
                                values[3601] = Some(
                                    TermAction::Shift(ShiftTarget::new(141, false)),
                                );
                                values[3602] = Some(
                                    TermAction::Shift(ShiftTarget::new(147, false)),
                                );
                                values[3603] = Some(
                                    TermAction::Shift(ShiftTarget::new(152, false)),
                                );
                                values[3604] = Some(
                                    TermAction::Shift(ShiftTarget::new(156, false)),
                                );
                                values[3605] = Some(
                                    TermAction::Shift(ShiftTarget::new(160, false)),
                                );
                                values[3606] = Some(
                                    TermAction::Shift(ShiftTarget::new(164, false)),
                                );
                                values[3608] = Some(
                                    TermAction::Shift(ShiftTarget::new(168, false)),
                                );
                                values[3609] = Some(
                                    TermAction::Shift(ShiftTarget::new(173, false)),
                                );
                                values[3611] = Some(
                                    TermAction::Shift(ShiftTarget::new(178, false)),
                                );
                                values[3612] = Some(
                                    TermAction::Shift(ShiftTarget::new(182, false)),
                                );
                                values[3613] = Some(
                                    TermAction::Shift(ShiftTarget::new(201, false)),
                                );
                                values[3621] = Some(
                                    TermAction::Shift(ShiftTarget::new(206, true)),
                                );
                                values[3622] = Some(
                                    TermAction::Shift(ShiftTarget::new(116, false)),
                                );
                                values[3623] = Some(TermAction::Reduce(104));
                                values[3627] = Some(TermAction::Reduce(104));
                                values[3668] = Some(TermAction::Reduce(104));
                                values[3669] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[3680] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[3682] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, true)),
                                );
                                values[3713] = Some(
                                    TermAction::Shift(ShiftTarget::new(118, true)),
                                );
                                values[3714] = Some(
                                    TermAction::Shift(ShiftTarget::new(119, false)),
                                );
                                values[3715] = Some(TermAction::Reduce(83));
                                values[3719] = Some(TermAction::Reduce(83));
                                values[3760] = Some(TermAction::Reduce(83));
                                values[3761] = Some(TermAction::Reduce(177));
                                values[3772] = Some(TermAction::Reduce(177));
                                values[3774] = Some(TermAction::Reduce(177));
                                values[3798] = Some(TermAction::Reduce(177));
                                values[3799] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[3810] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[3812] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, true)),
                                );
                                values[3836] = Some(TermAction::Reduce(179));
                                values[3837] = Some(TermAction::Reduce(178));
                                values[3848] = Some(TermAction::Reduce(178));
                                values[3850] = Some(TermAction::Reduce(178));
                                values[3874] = Some(TermAction::Reduce(178));
                                values[3875] = Some(
                                    TermAction::Shift(ShiftTarget::new(124, false)),
                                );
                                values[3876] = Some(TermAction::Reduce(82));
                                values[3880] = Some(TermAction::Reduce(82));
                                values[3921] = Some(TermAction::Reduce(82));
                                values[3922] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[3933] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[3935] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, true)),
                                );
                                values[3966] = Some(
                                    TermAction::Shift(ShiftTarget::new(126, true)),
                                );
                                values[3967] = Some(
                                    TermAction::Shift(ShiftTarget::new(127, false)),
                                );
                                values[3968] = Some(TermAction::Reduce(85));
                                values[3972] = Some(TermAction::Reduce(85));
                                values[4013] = Some(TermAction::Reduce(85));
                                values[4014] = Some(
                                    TermAction::Shift(ShiftTarget::new(129, false)),
                                );
                                values[4015] = Some(TermAction::Reduce(84));
                                values[4019] = Some(TermAction::Reduce(84));
                                values[4060] = Some(TermAction::Reduce(84));
                                values[4061] = Some(
                                    TermAction::Shift(ShiftTarget::new(131, true)),
                                );
                                values[4105] = Some(
                                    TermAction::Shift(ShiftTarget::new(139, true)),
                                );
                                values[4106] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4107] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4108] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4109] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4110] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4111] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4112] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4113] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4114] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4115] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4116] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4117] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4118] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4119] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4120] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4121] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4122] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4123] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4124] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4125] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4126] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4127] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4128] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4129] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4130] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4131] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4132] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4133] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4134] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4135] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4136] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4137] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4138] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4139] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4140] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4141] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4142] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4143] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, false)),
                                );
                                values[4144] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4145] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4146] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4147] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4148] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4149] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4150] = Some(TermAction::Reduce(74));
                                values[4154] = Some(TermAction::Reduce(74));
                                values[4195] = Some(TermAction::Reduce(74));
                                values[4196] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, false)),
                                );
                                values[4197] = Some(TermAction::Reduce(73));
                                values[4201] = Some(TermAction::Reduce(73));
                                values[4242] = Some(TermAction::Reduce(73));
                                values[4243] = Some(TermAction::Reduce(174));
                                values[4244] = Some(TermAction::Reduce(174));
                                values[4245] = Some(TermAction::Reduce(174));
                                values[4246] = Some(TermAction::Reduce(174));
                                values[4247] = Some(TermAction::Reduce(174));
                                values[4248] = Some(TermAction::Reduce(174));
                                values[4249] = Some(TermAction::Reduce(174));
                                values[4250] = Some(TermAction::Reduce(174));
                                values[4251] = Some(TermAction::Reduce(174));
                                values[4252] = Some(TermAction::Reduce(174));
                                values[4253] = Some(TermAction::Reduce(174));
                                values[4254] = Some(TermAction::Reduce(174));
                                values[4255] = Some(TermAction::Reduce(174));
                                values[4256] = Some(TermAction::Reduce(174));
                                values[4257] = Some(TermAction::Reduce(174));
                                values[4258] = Some(TermAction::Reduce(174));
                                values[4259] = Some(TermAction::Reduce(174));
                                values[4260] = Some(TermAction::Reduce(174));
                                values[4261] = Some(TermAction::Reduce(174));
                                values[4262] = Some(TermAction::Reduce(174));
                                values[4263] = Some(TermAction::Reduce(174));
                                values[4264] = Some(TermAction::Reduce(174));
                                values[4265] = Some(TermAction::Reduce(174));
                                values[4266] = Some(TermAction::Reduce(174));
                                values[4267] = Some(TermAction::Reduce(174));
                                values[4268] = Some(TermAction::Reduce(174));
                                values[4269] = Some(TermAction::Reduce(174));
                                values[4270] = Some(TermAction::Reduce(174));
                                values[4271] = Some(TermAction::Reduce(174));
                                values[4272] = Some(TermAction::Reduce(174));
                                values[4273] = Some(TermAction::Reduce(174));
                                values[4274] = Some(TermAction::Reduce(174));
                                values[4275] = Some(TermAction::Reduce(174));
                                values[4276] = Some(TermAction::Reduce(174));
                                values[4277] = Some(TermAction::Reduce(174));
                                values[4278] = Some(TermAction::Reduce(174));
                                values[4279] = Some(TermAction::Reduce(174));
                                values[4280] = Some(TermAction::Reduce(174));
                                values[4281] = Some(TermAction::Reduce(174));
                                values[4282] = Some(TermAction::Reduce(174));
                                values[4283] = Some(TermAction::Reduce(174));
                                values[4284] = Some(TermAction::Reduce(174));
                                values[4285] = Some(TermAction::Reduce(174));
                                values[4286] = Some(TermAction::Reduce(174));
                                values[4287] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4288] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4289] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4290] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4291] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4292] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4293] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4294] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4295] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4296] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4297] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4298] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4299] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4300] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4301] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4302] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4303] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4304] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4305] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4306] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4307] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4308] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4309] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4310] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4311] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4312] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4313] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4314] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4315] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4316] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4317] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4318] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4319] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4320] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4321] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4322] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4323] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4324] = Some(TermAction::Reduce(176));
                                values[4325] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4326] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4327] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4328] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4329] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4330] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4331] = Some(TermAction::Reduce(175));
                                values[4332] = Some(TermAction::Reduce(175));
                                values[4333] = Some(TermAction::Reduce(175));
                                values[4334] = Some(TermAction::Reduce(175));
                                values[4335] = Some(TermAction::Reduce(175));
                                values[4336] = Some(TermAction::Reduce(175));
                                values[4337] = Some(TermAction::Reduce(175));
                                values[4338] = Some(TermAction::Reduce(175));
                                values[4339] = Some(TermAction::Reduce(175));
                                values[4340] = Some(TermAction::Reduce(175));
                                values[4341] = Some(TermAction::Reduce(175));
                                values[4342] = Some(TermAction::Reduce(175));
                                values[4343] = Some(TermAction::Reduce(175));
                                values[4344] = Some(TermAction::Reduce(175));
                                values[4345] = Some(TermAction::Reduce(175));
                                values[4346] = Some(TermAction::Reduce(175));
                                values[4347] = Some(TermAction::Reduce(175));
                                values[4348] = Some(TermAction::Reduce(175));
                                values[4349] = Some(TermAction::Reduce(175));
                                values[4350] = Some(TermAction::Reduce(175));
                                values[4351] = Some(TermAction::Reduce(175));
                                values[4352] = Some(TermAction::Reduce(175));
                                values[4353] = Some(TermAction::Reduce(175));
                                values[4354] = Some(TermAction::Reduce(175));
                                values[4355] = Some(TermAction::Reduce(175));
                                values[4356] = Some(TermAction::Reduce(175));
                                values[4357] = Some(TermAction::Reduce(175));
                                values[4358] = Some(TermAction::Reduce(175));
                                values[4359] = Some(TermAction::Reduce(175));
                                values[4360] = Some(TermAction::Reduce(175));
                                values[4361] = Some(TermAction::Reduce(175));
                                values[4362] = Some(TermAction::Reduce(175));
                                values[4363] = Some(TermAction::Reduce(175));
                                values[4364] = Some(TermAction::Reduce(175));
                                values[4365] = Some(TermAction::Reduce(175));
                                values[4366] = Some(TermAction::Reduce(175));
                                values[4367] = Some(TermAction::Reduce(175));
                                values[4368] = Some(TermAction::Reduce(175));
                                values[4369] = Some(TermAction::Reduce(175));
                                values[4370] = Some(TermAction::Reduce(175));
                                values[4371] = Some(TermAction::Reduce(175));
                                values[4372] = Some(TermAction::Reduce(175));
                                values[4373] = Some(TermAction::Reduce(175));
                                values[4374] = Some(TermAction::Reduce(175));
                                values[4375] = Some(TermAction::Reduce(69));
                                values[4376] = Some(
                                    TermAction::Shift(ShiftTarget::new(140, false)),
                                );
                                values[4377] = Some(TermAction::Reduce(75));
                                values[4381] = Some(TermAction::Reduce(75));
                                values[4422] = Some(TermAction::Reduce(75));
                                values[4423] = Some(
                                    TermAction::Shift(ShiftTarget::new(142, true)),
                                );
                                values[4467] = Some(
                                    TermAction::Shift(ShiftTarget::new(145, true)),
                                );
                                values[4468] = Some(
                                    TermAction::Shift(ShiftTarget::new(107, true)),
                                );
                                values[4489] = Some(TermAction::Reduce(58));
                                values[4496] = Some(
                                    TermAction::Shift(ShiftTarget::new(108, true)),
                                );
                                values[4497] = Some(
                                    TermAction::Shift(ShiftTarget::new(144, false)),
                                );
                                values[4498] = Some(TermAction::Reduce(76));
                                values[4502] = Some(TermAction::Reduce(76));
                                values[4543] = Some(TermAction::Reduce(76));
                                values[4544] = Some(
                                    TermAction::Shift(ShiftTarget::new(146, false)),
                                );
                                values[4545] = Some(TermAction::Reduce(77));
                                values[4549] = Some(TermAction::Reduce(77));
                                values[4590] = Some(TermAction::Reduce(77));
                                values[4591] = Some(
                                    TermAction::Shift(ShiftTarget::new(148, true)),
                                );
                                values[4635] = Some(
                                    TermAction::Shift(ShiftTarget::new(150, true)),
                                );
                                values[4636] = Some(
                                    TermAction::Shift(ShiftTarget::new(149, false)),
                                );
                                values[4637] = Some(TermAction::Reduce(78));
                                values[4641] = Some(TermAction::Reduce(78));
                                values[4682] = Some(TermAction::Reduce(78));
                                values[4683] = Some(
                                    TermAction::Shift(ShiftTarget::new(151, false)),
                                );
                                values[4684] = Some(TermAction::Reduce(79));
                                values[4688] = Some(TermAction::Reduce(79));
                                values[4729] = Some(TermAction::Reduce(79));
                                values[4730] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4731] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4732] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4733] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4734] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4735] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4736] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4737] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4738] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4739] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4740] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4741] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4742] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4743] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4744] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4745] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4746] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4747] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4748] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4749] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4750] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4751] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4752] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4753] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4754] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4755] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4756] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4757] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4758] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4759] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4760] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4761] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4762] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4763] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4764] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4765] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4766] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4767] = Some(
                                    TermAction::Shift(ShiftTarget::new(153, false)),
                                );
                                values[4768] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4769] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4770] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4771] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4772] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4773] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4774] = Some(TermAction::Reduce(81));
                                values[4778] = Some(TermAction::Reduce(81));
                                values[4819] = Some(TermAction::Reduce(81));
                                values[4820] = Some(
                                    TermAction::Shift(ShiftTarget::new(155, false)),
                                );
                                values[4821] = Some(TermAction::Reduce(80));
                                values[4825] = Some(TermAction::Reduce(80));
                                values[4866] = Some(TermAction::Reduce(80));
                                values[4867] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4868] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4869] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4870] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4871] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4872] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4873] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4874] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4875] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4876] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4877] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4878] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4879] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4880] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4881] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4882] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4883] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4884] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4885] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4886] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4887] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4888] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4889] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4890] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4891] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4892] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4893] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4894] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4895] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4896] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4897] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4898] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4899] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4900] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4901] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4902] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4903] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4904] = Some(
                                    TermAction::Shift(ShiftTarget::new(157, false)),
                                );
                                values[4905] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4906] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4907] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4908] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4909] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4910] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4911] = Some(TermAction::Reduce(89));
                                values[4915] = Some(TermAction::Reduce(89));
                                values[4956] = Some(TermAction::Reduce(89));
                                values[4957] = Some(
                                    TermAction::Shift(ShiftTarget::new(159, false)),
                                );
                                values[4958] = Some(TermAction::Reduce(88));
                                values[4962] = Some(TermAction::Reduce(88));
                                values[5003] = Some(TermAction::Reduce(88));
                                values[5004] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5005] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5006] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5007] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5008] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5009] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5010] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5011] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5012] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5013] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5014] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5015] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5016] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5017] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5018] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5019] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5020] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5021] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5022] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5023] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5024] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5025] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5026] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5027] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5028] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5029] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5030] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5031] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5032] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5033] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5034] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5035] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5036] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5037] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5038] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5039] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5040] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5041] = Some(
                                    TermAction::Shift(ShiftTarget::new(161, false)),
                                );
                                values[5042] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5043] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5044] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5045] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5046] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5047] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5048] = Some(TermAction::Reduce(91));
                                values[5052] = Some(TermAction::Reduce(91));
                                values[5093] = Some(TermAction::Reduce(91));
                                values[5094] = Some(
                                    TermAction::Shift(ShiftTarget::new(163, false)),
                                );
                                values[5095] = Some(TermAction::Reduce(90));
                                values[5099] = Some(TermAction::Reduce(90));
                                values[5140] = Some(TermAction::Reduce(90));
                                values[5141] = Some(
                                    TermAction::Shift(ShiftTarget::new(165, false)),
                                );
                                values[5148] = Some(
                                    TermAction::Shift(ShiftTarget::new(166, true)),
                                );
                                values[5149] = Some(TermAction::Reduce(92));
                                values[5153] = Some(TermAction::Reduce(92));
                                values[5194] = Some(TermAction::Reduce(92));
                                values[5195] = Some(
                                    TermAction::Shift(ShiftTarget::new(167, false)),
                                );
                                values[5196] = Some(TermAction::Reduce(93));
                                values[5200] = Some(TermAction::Reduce(93));
                                values[5241] = Some(TermAction::Reduce(93));
                                values[5242] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[5253] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[5255] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, true)),
                                );
                                values[5286] = Some(
                                    TermAction::Shift(ShiftTarget::new(169, true)),
                                );
                                values[5287] = Some(
                                    TermAction::Shift(ShiftTarget::new(170, false)),
                                );
                                values[5288] = Some(TermAction::Reduce(87));
                                values[5292] = Some(TermAction::Reduce(87));
                                values[5333] = Some(TermAction::Reduce(87));
                                values[5334] = Some(
                                    TermAction::Shift(ShiftTarget::new(172, false)),
                                );
                                values[5335] = Some(TermAction::Reduce(86));
                                values[5339] = Some(TermAction::Reduce(86));
                                values[5380] = Some(TermAction::Reduce(86));
                                values[5381] = Some(
                                    TermAction::Shift(ShiftTarget::new(174, true)),
                                );
                                values[5425] = Some(
                                    TermAction::Shift(ShiftTarget::new(176, true)),
                                );
                                values[5426] = Some(
                                    TermAction::Shift(ShiftTarget::new(175, false)),
                                );
                                values[5427] = Some(TermAction::Reduce(94));
                                values[5431] = Some(TermAction::Reduce(94));
                                values[5472] = Some(TermAction::Reduce(94));
                                values[5473] = Some(
                                    TermAction::Shift(ShiftTarget::new(177, false)),
                                );
                                values[5474] = Some(TermAction::Reduce(95));
                                values[5478] = Some(TermAction::Reduce(95));
                                values[5519] = Some(TermAction::Reduce(95));
                                values[5520] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5521] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5522] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5523] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5524] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5525] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5526] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5527] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5528] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5529] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5530] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5531] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5532] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5533] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5534] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5535] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5536] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5537] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5538] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5539] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5540] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5541] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5542] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5543] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5544] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5545] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5546] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5547] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5548] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5549] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5550] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5551] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5552] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5553] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5554] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5555] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5556] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5557] = Some(
                                    TermAction::Shift(ShiftTarget::new(179, false)),
                                );
                                values[5558] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5559] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5560] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5561] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5562] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5563] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[5564] = Some(TermAction::Reduce(97));
                                values[5568] = Some(TermAction::Reduce(97));
                                values[5609] = Some(TermAction::Reduce(97));
                                values[5610] = Some(
                                    TermAction::Shift(ShiftTarget::new(181, false)),
                                );
                                values[5611] = Some(TermAction::Reduce(96));
                                values[5615] = Some(TermAction::Reduce(96));
                                values[5656] = Some(TermAction::Reduce(96));
                                values[5657] = Some(
                                    TermAction::Shift(ShiftTarget::new(183, true)),
                                );
                                values[5701] = Some(
                                    TermAction::Shift(ShiftTarget::new(199, true)),
                                );
                                values[5702] = Some(
                                    TermAction::Shift(ShiftTarget::new(184, false)),
                                );
                                values[5722] = Some(
                                    TermAction::Shift(ShiftTarget::new(198, false)),
                                );
                                values[5723] = Some(
                                    TermAction::Shift(ShiftTarget::new(185, true)),
                                );
                                values[5730] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[5731] = Some(
                                    TermAction::Shift(ShiftTarget::new(186, false)),
                                );
                                values[5734] = Some(
                                    TermAction::Shift(ShiftTarget::new(187, true)),
                                );
                                values[5736] = Some(
                                    TermAction::Shift(ShiftTarget::new(190, true)),
                                );
                                values[5742] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[5767] = Some(
                                    TermAction::Shift(ShiftTarget::new(193, true)),
                                );
                                values[5768] = Some(TermAction::Reduce(62));
                                values[5769] = Some(TermAction::Reduce(63));
                                values[5770] = Some(TermAction::Reduce(64));
                                values[5795] = Some(
                                    TermAction::Shift(ShiftTarget::new(188, false)),
                                );
                                values[5796] = Some(
                                    TermAction::Shift(ShiftTarget::new(189, true)),
                                );
                                values[5797] = Some(TermAction::Reduce(67));
                                values[5798] = Some(TermAction::Reduce(65));
                                values[5823] = Some(
                                    TermAction::Shift(ShiftTarget::new(191, false)),
                                );
                                values[5824] = Some(
                                    TermAction::Shift(ShiftTarget::new(192, true)),
                                );
                                values[5825] = Some(TermAction::Reduce(66));
                                values[5826] = Some(TermAction::Reduce(102));
                                values[5830] = Some(TermAction::Reduce(102));
                                values[5871] = Some(TermAction::Reduce(102));
                                values[5872] = Some(TermAction::Reduce(68));
                                values[5873] = Some(TermAction::Reduce(101));
                                values[5877] = Some(TermAction::Reduce(101));
                                values[5918] = Some(TermAction::Reduce(101));
                                values[5919] = Some(TermAction::Reduce(100));
                                values[5923] = Some(TermAction::Reduce(100));
                                values[5964] = Some(TermAction::Reduce(100));
                                values[5965] = Some(
                                    TermAction::Shift(ShiftTarget::new(200, false)),
                                );
                                values[5966] = Some(TermAction::Reduce(103));
                                values[5970] = Some(TermAction::Reduce(103));
                                values[6011] = Some(TermAction::Reduce(103));
                                values[6012] = Some(
                                    TermAction::Shift(ShiftTarget::new(202, true)),
                                );
                                values[6056] = Some(
                                    TermAction::Shift(ShiftTarget::new(204, true)),
                                );
                                values[6057] = Some(
                                    TermAction::Shift(ShiftTarget::new(203, false)),
                                );
                                values[6058] = Some(TermAction::Reduce(98));
                                values[6062] = Some(TermAction::Reduce(98));
                                values[6103] = Some(TermAction::Reduce(98));
                                values[6104] = Some(
                                    TermAction::Shift(ShiftTarget::new(205, false)),
                                );
                                values[6105] = Some(TermAction::Reduce(99));
                                values[6109] = Some(TermAction::Reduce(99));
                                values[6150] = Some(TermAction::Reduce(99));
                                values[6151] = Some(
                                    TermAction::Shift(ShiftTarget::new(207, false)),
                                );
                                values[6152] = Some(TermAction::Reduce(105));
                                values[6156] = Some(TermAction::Reduce(105));
                                values[6197] = Some(TermAction::Reduce(105));
                                values[6198] = Some(TermAction::Reduce(72));
                                values[6202] = Some(TermAction::Reduce(72));
                                values[6243] = Some(TermAction::Reduce(72));
                                values[6244] = Some(TermAction::Reduce(71));
                                values[6248] = Some(TermAction::Reduce(71));
                                values[6289] = Some(
                                    TermAction::Shift(ShiftTarget::new(210, true)),
                                );
                                values
                            },
                            spans: &[
                                (0, 46, 1),
                                (1, 0, 5),
                                (6, 0, 5),
                                (11, 2, 14),
                                (25, 2, 1),
                                (26, 2, 1),
                                (27, 0, 45),
                                (72, 0, 45),
                                (117, 0, 45),
                                (162, 0, 45),
                                (207, 0, 45),
                                (252, 0, 0),
                                (252, 0, 20),
                                (272, 0, 45),
                                (317, 0, 45),
                                (362, 0, 45),
                                (407, 0, 45),
                                (452, 0, 45),
                                (497, 0, 45),
                                (542, 0, 45),
                                (587, 0, 45),
                                (632, 0, 44),
                                (676, 0, 45),
                                (721, 0, 21),
                                (742, 0, 21),
                                (763, 0, 44),
                                (807, 11, 34),
                                (841, 0, 21),
                                (862, 0, 21),
                                (883, 0, 44),
                                (927, 13, 32),
                                (959, 0, 21),
                                (980, 0, 21),
                                (1001, 20, 1),
                                (1002, 0, 45),
                                (1047, 0, 21),
                                (1068, 0, 21),
                                (1089, 0, 21),
                                (1110, 20, 1),
                                (1111, 0, 45),
                                (1156, 0, 45),
                                (1201, 9, 35),
                                (1236, 0, 20),
                                (1256, 18, 1),
                                (1257, 0, 45),
                                (1302, 0, 44),
                                (1346, 0, 45),
                                (1391, 0, 45),
                                (1436, 0, 45),
                                (1481, 0, 45),
                                (1526, 0, 45),
                                (1571, 0, 45),
                                (1616, 0, 45),
                                (1661, 0, 45),
                                (1706, 0, 45),
                                (1751, 0, 20),
                                (1771, 0, 45),
                                (1816, 0, 20),
                                (1836, 0, 44),
                                (1880, 3, 16),
                                (1896, 3, 16),
                                (1912, 0, 20),
                                (1932, 3, 16),
                                (1948, 18, 1),
                                (1949, 0, 45),
                                (1994, 9, 36),
                                (2030, 0, 45),
                                (2075, 18, 1),
                                (2076, 9, 32),
                                (2108, 9, 10),
                                (2118, 9, 32),
                                (2150, 9, 10),
                                (2160, 18, 1),
                                (2161, 9, 10),
                                (2171, 0, 45),
                                (2216, 18, 1),
                                (2217, 18, 1),
                                (2218, 18, 1),
                                (2219, 18, 1),
                                (2220, 18, 1),
                                (2221, 0, 45),
                                (2266, 18, 1),
                                (2267, 0, 45),
                                (2312, 0, 45),
                                (2357, 3, 42),
                                (2399, 0, 45),
                                (2444, 3, 42),
                                (2486, 0, 45),
                                (2531, 0, 45),
                                (2576, 0, 45),
                                (2621, 0, 45),
                                (2666, 3, 42),
                                (2708, 30, 15),
                                (2723, 0, 45),
                                (2768, 0, 45),
                                (2813, 0, 45),
                                (2858, 0, 45),
                                (2903, 3, 42),
                                (2945, 3, 42),
                                (2987, 10, 35),
                                (3022, 3, 42),
                                (3064, 3, 42),
                                (3106, 3, 42),
                                (3148, 3, 42),
                                (3190, 3, 42),
                                (3232, 3, 42),
                                (3274, 3, 42),
                                (3316, 3, 42),
                                (3358, 3, 42),
                                (3400, 3, 42),
                                (3442, 0, 46),
                                (3488, 37, 1),
                                (3489, 0, 46),
                                (3535, 3, 42),
                                (3577, 0, 45),
                                (3622, 37, 1),
                                (3623, 0, 46),
                                (3669, 0, 45),
                                (3714, 37, 1),
                                (3715, 0, 46),
                                (3761, 0, 38),
                                (3799, 0, 38),
                                (3837, 0, 38),
                                (3875, 37, 1),
                                (3876, 0, 46),
                                (3922, 0, 45),
                                (3967, 37, 1),
                                (3968, 0, 46),
                                (4014, 37, 1),
                                (4015, 0, 46),
                                (4061, 0, 45),
                                (4106, 0, 44),
                                (4150, 0, 46),
                                (4196, 37, 1),
                                (4197, 0, 46),
                                (4243, 0, 44),
                                (4287, 0, 44),
                                (4331, 0, 44),
                                (4375, 37, 1),
                                (4376, 37, 1),
                                (4377, 0, 46),
                                (4423, 0, 45),
                                (4468, 16, 29),
                                (4497, 37, 1),
                                (4498, 0, 46),
                                (4544, 37, 1),
                                (4545, 0, 46),
                                (4591, 0, 45),
                                (4636, 37, 1),
                                (4637, 0, 46),
                                (4683, 37, 1),
                                (4684, 0, 46),
                                (4730, 0, 44),
                                (4774, 0, 46),
                                (4820, 37, 1),
                                (4821, 0, 46),
                                (4867, 0, 44),
                                (4911, 0, 46),
                                (4957, 37, 1),
                                (4958, 0, 46),
                                (5004, 0, 44),
                                (5048, 0, 46),
                                (5094, 37, 1),
                                (5095, 0, 46),
                                (5141, 37, 8),
                                (5149, 0, 46),
                                (5195, 37, 1),
                                (5196, 0, 46),
                                (5242, 0, 45),
                                (5287, 37, 1),
                                (5288, 0, 46),
                                (5334, 37, 1),
                                (5335, 0, 46),
                                (5381, 0, 45),
                                (5426, 37, 1),
                                (5427, 0, 46),
                                (5473, 37, 1),
                                (5474, 0, 46),
                                (5520, 0, 44),
                                (5564, 0, 46),
                                (5610, 37, 1),
                                (5611, 0, 46),
                                (5657, 0, 45),
                                (5702, 17, 21),
                                (5723, 0, 45),
                                (5768, 18, 1),
                                (5769, 18, 1),
                                (5770, 18, 26),
                                (5796, 11, 1),
                                (5797, 18, 1),
                                (5798, 18, 26),
                                (5824, 13, 1),
                                (5825, 18, 1),
                                (5826, 0, 0),
                                (5826, 0, 46),
                                (5872, 18, 1),
                                (5873, 0, 0),
                                (5873, 0, 46),
                                (5919, 0, 46),
                                (5965, 37, 1),
                                (5966, 0, 46),
                                (6012, 0, 45),
                                (6057, 37, 1),
                                (6058, 0, 46),
                                (6104, 37, 1),
                                (6105, 0, 46),
                                (6151, 37, 1),
                                (6152, 0, 46),
                                (6198, 0, 46),
                                (6244, 0, 46),
                                (6290, 0, 0),
                            ],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 338usize];
                                values[0] = Some(ShiftTarget::new(2, true));
                                values[1] = Some(ShiftTarget::new(209, true));
                                values[2] = Some(ShiftTarget::new(208, true));
                                values[3] = Some(ShiftTarget::new(5, true));
                                values[4] = Some(ShiftTarget::new(84, true));
                                values[5] = Some(ShiftTarget::new(113, true));
                                values[7] = Some(ShiftTarget::new(87, true));
                                values[9] = Some(ShiftTarget::new(40, true));
                                values[10] = Some(ShiftTarget::new(88, true));
                                values[20] = Some(ShiftTarget::new(89, true));
                                values[21] = Some(ShiftTarget::new(91, true));
                                values[22] = Some(ShiftTarget::new(40, true));
                                values[23] = Some(ShiftTarget::new(83, true));
                                values[24] = Some(ShiftTarget::new(40, true));
                                values[25] = Some(ShiftTarget::new(41, true));
                                values[26] = Some(ShiftTarget::new(40, true));
                                values[27] = Some(ShiftTarget::new(45, true));
                                values[44] = Some(ShiftTarget::new(57, true));
                                values[45] = Some(ShiftTarget::new(59, true));
                                values[46] = Some(ShiftTarget::new(60, true));
                                values[47] = Some(ShiftTarget::new(63, true));
                                values[48] = Some(ShiftTarget::new(20, true));
                                values[49] = Some(ShiftTarget::new(35, true));
                                values[66] = Some(ShiftTarget::new(36, true));
                                values[67] = Some(ShiftTarget::new(38, true));
                                values[68] = Some(ShiftTarget::new(37, true));
                                values[69] = Some(ShiftTarget::new(40, true));
                                values[70] = Some(ShiftTarget::new(65, true));
                                values[71] = Some(ShiftTarget::new(40, true));
                                values[72] = Some(ShiftTarget::new(56, true));
                                values[73] = Some(ShiftTarget::new(40, true));
                                values[74] = Some(ShiftTarget::new(58, true));
                                values[75] = Some(ShiftTarget::new(40, true));
                                values[76] = Some(ShiftTarget::new(45, true));
                                values[93] = Some(ShiftTarget::new(57, true));
                                values[94] = Some(ShiftTarget::new(62, true));
                                values[95] = Some(ShiftTarget::new(79, true));
                                values[115] = Some(ShiftTarget::new(81, true));
                                values[116] = Some(ShiftTarget::new(73, true));
                                values[117] = Some(ShiftTarget::new(77, true));
                                values[118] = Some(ShiftTarget::new(69, true));
                                values[119] = Some(ShiftTarget::new(71, true));
                                values[120] = Some(ShiftTarget::new(76, true));
                                values[121] = Some(ShiftTarget::new(86, true));
                                values[123] = Some(ShiftTarget::new(87, true));
                                values[125] = Some(ShiftTarget::new(40, true));
                                values[126] = Some(ShiftTarget::new(88, true));
                                values[136] = Some(ShiftTarget::new(89, true));
                                values[137] = Some(ShiftTarget::new(91, true));
                                values[138] = Some(ShiftTarget::new(90, true));
                                values[140] = Some(ShiftTarget::new(40, true));
                                values[141] = Some(ShiftTarget::new(88, true));
                                values[142] = Some(ShiftTarget::new(103, true));
                                values[158] = Some(ShiftTarget::new(104, true));
                                values[159] = Some(ShiftTarget::new(106, true));
                                values[160] = Some(ShiftTarget::new(98, true));
                                values[161] = Some(ShiftTarget::new(105, true));
                                values[162] = Some(ShiftTarget::new(109, true));
                                values[163] = Some(ShiftTarget::new(120, true));
                                values[184] = Some(ShiftTarget::new(121, true));
                                values[185] = Some(ShiftTarget::new(123, true));
                                values[186] = Some(ShiftTarget::new(122, true));
                                values[187] = Some(ShiftTarget::new(120, true));
                                values[208] = Some(ShiftTarget::new(121, true));
                                values[209] = Some(ShiftTarget::new(128, true));
                                values[210] = Some(ShiftTarget::new(133, true));
                                values[226] = Some(ShiftTarget::new(135, true));
                                values[227] = Some(ShiftTarget::new(136, true));
                                values[228] = Some(ShiftTarget::new(138, true));
                                values[229] = Some(ShiftTarget::new(137, true));
                                values[230] = Some(ShiftTarget::new(143, true));
                                values[231] = Some(ShiftTarget::new(154, true));
                                values[247] = Some(ShiftTarget::new(135, true));
                                values[248] = Some(ShiftTarget::new(136, true));
                                values[249] = Some(ShiftTarget::new(138, true));
                                values[250] = Some(ShiftTarget::new(158, true));
                                values[266] = Some(ShiftTarget::new(135, true));
                                values[267] = Some(ShiftTarget::new(136, true));
                                values[268] = Some(ShiftTarget::new(138, true));
                                values[269] = Some(ShiftTarget::new(162, true));
                                values[285] = Some(ShiftTarget::new(135, true));
                                values[286] = Some(ShiftTarget::new(136, true));
                                values[287] = Some(ShiftTarget::new(138, true));
                                values[288] = Some(ShiftTarget::new(120, true));
                                values[309] = Some(ShiftTarget::new(121, true));
                                values[310] = Some(ShiftTarget::new(171, true));
                                values[311] = Some(ShiftTarget::new(180, true));
                                values[327] = Some(ShiftTarget::new(135, true));
                                values[328] = Some(ShiftTarget::new(136, true));
                                values[329] = Some(ShiftTarget::new(138, true));
                                values[330] = Some(ShiftTarget::new(195, true));
                                values[337] = Some(ShiftTarget::new(196, true));
                                values
                            },
                            spans: &[
                                (0, 0, 0),
                                (0, 16, 2),
                                (2, 0, 1),
                                (3, 1, 1),
                                (4, 0, 0),
                                (4, 0, 0),
                                (4, 2, 18),
                                (22, 0, 0),
                                (22, 7, 2),
                                (24, 0, 0),
                                (24, 0, 0),
                                (24, 0, 0),
                                (24, 7, 2),
                                (26, 0, 0),
                                (26, 0, 0),
                                (26, 0, 0),
                                (26, 0, 0),
                                (26, 7, 22),
                                (48, 22, 1),
                                (49, 0, 0),
                                (49, 6, 19),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 0, 0),
                                (68, 6, 1),
                                (69, 0, 0),
                                (69, 0, 0),
                                (69, 0, 0),
                                (69, 0, 0),
                                (69, 0, 0),
                                (69, 7, 2),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 0, 0),
                                (71, 7, 2),
                                (73, 0, 0),
                                (73, 7, 2),
                                (75, 0, 0),
                                (75, 0, 0),
                                (75, 0, 0),
                                (75, 7, 20),
                                (95, 0, 0),
                                (95, 0, 0),
                                (95, 0, 0),
                                (95, 9, 21),
                                (116, 10, 2),
                                (118, 0, 0),
                                (118, 30, 1),
                                (119, 0, 0),
                                (119, 30, 1),
                                (120, 0, 0),
                                (120, 0, 0),
                                (120, 0, 0),
                                (120, 11, 1),
                                (121, 0, 0),
                                (121, 0, 0),
                                (121, 0, 0),
                                (121, 0, 0),
                                (121, 0, 0),
                                (121, 0, 0),
                                (121, 0, 0),
                                (121, 0, 0),
                                (121, 0, 0),
                                (121, 0, 0),
                                (121, 3, 17),
                                (138, 0, 0),
                                (138, 0, 0),
                                (138, 0, 0),
                                (138, 5, 4),
                                (142, 0, 0),
                                (142, 4, 18),
                                (160, 0, 0),
                                (160, 13, 1),
                                (161, 0, 0),
                                (161, 0, 0),
                                (161, 0, 0),
                                (161, 0, 0),
                                (161, 0, 0),
                                (161, 0, 0),
                                (161, 0, 0),
                                (161, 0, 0),
                                (161, 0, 0),
                                (161, 0, 0),
                                (161, 4, 1),
                                (162, 0, 0),
                                (162, 12, 1),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 13, 23),
                                (186, 0, 0),
                                (186, 0, 0),
                                (186, 0, 0),
                                (186, 13, 1),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 13, 23),
                                (210, 0, 0),
                                (210, 0, 0),
                                (210, 0, 0),
                                (210, 0, 0),
                                (210, 0, 0),
                                (210, 15, 19),
                                (229, 0, 0),
                                (229, 0, 0),
                                (229, 0, 0),
                                (229, 0, 0),
                                (229, 31, 1),
                                (230, 0, 0),
                                (230, 0, 0),
                                (230, 0, 0),
                                (230, 0, 0),
                                (230, 0, 0),
                                (230, 12, 1),
                                (231, 0, 0),
                                (231, 0, 0),
                                (231, 0, 0),
                                (231, 0, 0),
                                (231, 0, 0),
                                (231, 0, 0),
                                (231, 0, 0),
                                (231, 0, 0),
                                (231, 0, 0),
                                (231, 15, 19),
                                (250, 0, 0),
                                (250, 0, 0),
                                (250, 0, 0),
                                (250, 15, 19),
                                (269, 0, 0),
                                (269, 0, 0),
                                (269, 0, 0),
                                (269, 15, 19),
                                (288, 0, 0),
                                (288, 0, 0),
                                (288, 0, 0),
                                (288, 0, 0),
                                (288, 0, 0),
                                (288, 0, 0),
                                (288, 0, 0),
                                (288, 13, 23),
                                (311, 0, 0),
                                (311, 0, 0),
                                (311, 0, 0),
                                (311, 0, 0),
                                (311, 0, 0),
                                (311, 0, 0),
                                (311, 0, 0),
                                (311, 0, 0),
                                (311, 0, 0),
                                (311, 15, 19),
                                (330, 0, 0),
                                (330, 0, 0),
                                (330, 0, 0),
                                (330, 0, 0),
                                (330, 0, 0),
                                (330, 7, 8),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                                (338, 0, 0),
                            ],
                            keys: &[],
                            ranks: None,
                        },
                        folds: &[
                            (
                                ShiftTarget::new(69, true),
                                FoldAction::from_packed(16777345u32),
                            ),
                            (
                                ShiftTarget::new(71, true),
                                FoldAction::from_packed(16777345u32),
                            ),
                        ],
                    }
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
        (5, 3, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (2, 3, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (5, 3, 0)
    }
}

// ==============================Generated Codes End===============================
