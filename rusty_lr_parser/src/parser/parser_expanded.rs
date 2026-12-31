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

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 45
# of states: 215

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
47: SepOptions -> comma ident
48: SepOptions -> comma SepQuantifier
49: SepOptions -> comma SepQuantifier comma ident
50: SepOptions -> error
51: SepOptions -> comma error
52: SepOptions -> comma SepQuantifier comma error
53: SepQuantifier -> plus question?
54: SepQuantifier -> star question?
55: Action -> bracegroup
56: Action -> error
57: Action ->
58: IdentOrLiteral -> ident
59: IdentOrLiteral -> byte_literal
60: IdentOrLiteral -> char_literal
61: AllowTarget -> ident
62: AllowTarget -> dollar
63: AllowTarget -> byte_literal
64: AllowTarget -> char_literal
65: AllowTarget -> char_literal minus char_literal
66: AllowTarget -> byte_literal minus byte_literal
67: AllowTarget -> TerminalSet
68: Directive -> percent token ident [^semicolon]+ semicolon
69: Directive -> percent token ident semicolon
70: Directive -> percent token error semicolon
71: Directive -> percent merge ident Action semicolon
72: Directive -> percent merge error semicolon
73: Directive -> percent start ident semicolon
74: Directive -> percent start error semicolon
75: Directive -> percent tokentype [^semicolon]+ semicolon
76: Directive -> percent tokentype semicolon
77: Directive -> percent userdata [^semicolon]+ semicolon
78: Directive -> percent userdata semicolon
79: Directive -> percent left IdentOrLiteral+ semicolon
80: Directive -> percent left error semicolon
81: Directive -> percent right IdentOrLiteral+ semicolon
82: Directive -> percent right error semicolon
83: Directive -> percent precedence IdentOrLiteral+ semicolon
84: Directive -> percent precedence error semicolon
85: Directive -> percent errortype [^semicolon]+ semicolon
86: Directive -> percent errortype semicolon
87: Directive -> percent moduleprefix [^semicolon]+ semicolon
88: Directive -> percent moduleprefix semicolon
89: Directive -> percent lalr semicolon
90: Directive -> percent lalr error semicolon
91: Directive -> percent optimize ident semicolon
92: Directive -> percent optimize error semicolon
93: Directive -> percent location [^semicolon]+ semicolon
94: Directive -> percent location semicolon
95: Directive -> percent deny ident semicolon
96: Directive -> percent deny error semicolon
97: Directive -> percent allow ident semicolon
98: Directive -> percent allow ident lparen AllowTarget rparen semicolon
99: Directive -> percent allow ident lparen error rparen semicolon
100: Directive -> percent allow error semicolon
101: Directive -> percent ident semicolon
102: Directive -> percent error semicolon
103: GrammarLine -> Rule
104: GrammarLine -> Directive
105: Grammar -> GrammarLine+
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
164: [^semicolon] -> userdata
165: [^semicolon] -> errortype
166: [^semicolon] -> moduleprefix
167: [^semicolon] -> lalr
168: [^semicolon] -> prec
169: [^semicolon] -> precedence
170: [^semicolon] -> optimize
171: [^semicolon] -> dprec
172: [^semicolon] -> location
173: [^semicolon] -> allow
174: [^semicolon] -> deny
175: [^semicolon]+ -> [^semicolon]
176: [^semicolon]+ -> [^semicolon]+ [^semicolon]
177: [^semicolon]+ -> [^semicolon]+
178: IdentOrLiteral+ -> IdentOrLiteral
179: IdentOrLiteral+ -> IdentOrLiteral+ IdentOrLiteral
180: IdentOrLiteral+ -> IdentOrLiteral+
181: GrammarLine+ -> GrammarLine
182: GrammarLine+ -> GrammarLine GrammarLine+
183: Augmented -> VirtualStart(0) Grammar eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr_core::__prelude::*;
/**Parse `Grammar` from an iterator of `Lexed` tokens.

`GrammarContext::new(data).parse(input)` returns the first successful `(value, userdata)` pair or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `()`
- **User data** `GrammarArgs`
- **Location** `Location`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. If the user data implements `Default`, `default()` also works. `new_in(data, allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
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
/// Call `reset(data)` before reusing the context.
pub type ParseError<__RustyLRAllocator = ::rusty_lr_core::__prelude::Global> =
    ::rusty_lr_core::parser::Failure<SyntaxError<__RustyLRAllocator>>;
#[allow(unused_imports)]
use ::rusty_lr_core::parser::allocation::PushValue as _;
#[allow(dead_code)]
/**Diagnostics carried by `Failure::Syntax` in [`ParseError`].

At a failing position, `term()` identifies the `Lexed` token or EOF. `location()` borrows the location of type `Location`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr_core::DefaultReduceActionError`. Each entry in `branch_errors` owns user data of type `GrammarArgs`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr_core::__prelude::Global> =
    ::rusty_lr_core::parser::nondeterministic::ParseError<
        Lexed,
        Location,
        ::rusty_lr_core::DefaultReduceActionError,
        GrammarArgs,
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
    userdata,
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
        assert!(value < 48usize, "Terminal class index out of bounds");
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
            TerminalClasses::userdata => "userdata",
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
            Lexed::UserData(_) => TerminalClasses::userdata,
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
    Action,
    IdentOrLiteral,
    AllowTarget,
    Directive,
    GrammarLine,
    Grammar,
    _MappedSymbolPlusInner19,
    _MappedSymbolStar20,
    _PrecDefPlusInner21,
    _PrecDefStar22,
    _caretQuestion23,
    _TerminalSetItemPlusInner24,
    _TerminalSetItemStar25,
    _PatternPlusInner26,
    _PatternStar27,
    __PatternStar27SepPlusInner28,
    __PatternStar27SepPlus29,
    _commaQuestion30,
    _questionQuestion31,
    _TermSet32,
    __TermSet32PlusInner33,
    __TermSet32Plus34,
    _IdentOrLiteralPlusInner35,
    _IdentOrLiteralPlus36,
    _GrammarLinePlus37,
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
            NonTerminals::Action => "Action",
            NonTerminals::IdentOrLiteral => "IdentOrLiteral",
            NonTerminals::AllowTarget => "AllowTarget",
            NonTerminals::Directive => "Directive",
            NonTerminals::GrammarLine => "GrammarLine",
            NonTerminals::Grammar => "Grammar",
            NonTerminals::_MappedSymbolPlusInner19 => "MappedSymbol+",
            NonTerminals::_MappedSymbolStar20 => "MappedSymbol*",
            NonTerminals::_PrecDefPlusInner21 => "PrecDef+",
            NonTerminals::_PrecDefStar22 => "PrecDef*",
            NonTerminals::_caretQuestion23 => "caret?",
            NonTerminals::_TerminalSetItemPlusInner24 => "TerminalSetItem+",
            NonTerminals::_TerminalSetItemStar25 => "TerminalSetItem*",
            NonTerminals::_PatternPlusInner26 => "Pattern+",
            NonTerminals::_PatternStar27 => "Pattern*",
            NonTerminals::__PatternStar27SepPlusInner28 => "$sep(Pattern*, pipe, +)",
            NonTerminals::__PatternStar27SepPlus29 => "$sep(Pattern*, pipe, +)",
            NonTerminals::_commaQuestion30 => "comma?",
            NonTerminals::_questionQuestion31 => "question?",
            NonTerminals::_TermSet32 => "[^semicolon]",
            NonTerminals::__TermSet32PlusInner33 => "[^semicolon]+",
            NonTerminals::__TermSet32Plus34 => "[^semicolon]+",
            NonTerminals::_IdentOrLiteralPlusInner35 => "IdentOrLiteral+",
            NonTerminals::_IdentOrLiteralPlus36 => "IdentOrLiteral+",
            NonTerminals::_GrammarLinePlus37 => "GrammarLine+",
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
            NonTerminals::Action => None,
            NonTerminals::IdentOrLiteral => None,
            NonTerminals::AllowTarget => None,
            NonTerminals::Directive => None,
            NonTerminals::GrammarLine => None,
            NonTerminals::Grammar => None,
            NonTerminals::_MappedSymbolPlusInner19 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_MappedSymbolStar20 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_PrecDefPlusInner21 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_PrecDefStar22 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_caretQuestion23 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_TerminalSetItemPlusInner24 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TerminalSetItemStar25 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_PatternPlusInner26 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_PatternStar27 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::__PatternStar27SepPlusInner28 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__PatternStar27SepPlus29 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_commaQuestion30 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_questionQuestion31 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_TermSet32 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::__TermSet32PlusInner33 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__TermSet32Plus34 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_IdentOrLiteralPlusInner35 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_IdentOrLiteralPlus36 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_GrammarLinePlus37 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusRight)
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
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<
    __RustyLRAllocator,
    Lexed,
    ::rusty_lr_core::__prelude::Box<RuleDefArgs, __RustyLRAllocator>,
    Option<Group>,
    Vec<RuleLineArgs>,
    ::rusty_lr_core::__prelude::Box<RuleLineArgs, __RustyLRAllocator>,
    ::rusty_lr_core::__prelude::Box<PrecDPrecArgs, __RustyLRAllocator>,
    ::rusty_lr_core::__prelude::Box<(Option<Located<String>>, PatternArgs), __RustyLRAllocator>,
    TerminalSetItem,
    TerminalSet,
    PatternArgs,
    (bool, bool, Option<Location>),
    (bool, bool),
    IdentOrLiteral,
    AllowTarget,
    Vec<(Option<Located<String>>, PatternArgs), __RustyLRAllocator>,
    Vec<PrecDPrecArgs, __RustyLRAllocator>,
    Option<Lexed>,
    Vec<TerminalSetItem, __RustyLRAllocator>,
    Vec<PatternArgs, __RustyLRAllocator>,
    Vec<Vec<PatternArgs, __RustyLRAllocator>, __RustyLRAllocator>,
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
    type StartType = ();
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: __Data<__RustyLRAllocator>) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            __Data::<__RustyLRAllocator>::Empty => Some(()),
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
    fn custom_reduce_action_0(
        mut ident: Lexed,
        mut __rustylr_location_ident: Location,
        __rustylr_allocator: __RustyLRAllocator,
        data: &mut GrammarArgs,
    ) -> Result<Option<Location>, ::rusty_lr_core::DefaultReduceActionError> {
        Ok({
            let Lexed::Ident(ident) = ident else { unreachable!("SepTrailing") };
            if ident == "trailing" {
                Some(__rustylr_location_ident)
            } else {
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected 'trailing' in $sep".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#repetition-and-lists"
                            .to_string(),
                        location: __rustylr_location_ident,
                    });
                None
            }
        })
    }
    fn custom_reduce_action_1(
        mut t: Vec<Lexed, __RustyLRAllocator>,
        __rustylr_allocator: __RustyLRAllocator,
        data: &mut GrammarArgs,
    ) -> Result<TokenStream, ::rusty_lr_core::DefaultReduceActionError> {
        Ok({
            let mut tokens = TokenStream::new();
            for token in t.into_iter() {
                token.append_to_stream(&mut tokens);
            }
            tokens
        })
    }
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
    ) -> RuleDefArgs {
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
    ) -> Vec<RuleLineArgs> {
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
    ) -> RuleLineArgs {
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
    ) -> PrecDPrecArgs {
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
    ) -> (Option<Located<String>>, PatternArgs) {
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
    ) -> TerminalSetItem {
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
    ) -> TerminalSet {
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
    ) -> PatternArgs {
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
    ) -> (bool, bool, Option<Location>) {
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
    ) -> IdentOrLiteral {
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
    ) -> AllowTarget {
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
    ) -> Vec<(Option<Located<String>>, PatternArgs), __RustyLRAllocator> {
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
    ) -> Vec<PrecDPrecArgs, __RustyLRAllocator> {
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
    ) -> Option<Lexed> {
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
    ) -> Vec<TerminalSetItem, __RustyLRAllocator> {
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
    ) -> Vec<PatternArgs, __RustyLRAllocator> {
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
    ) -> Vec<Vec<PatternArgs, __RustyLRAllocator>, __RustyLRAllocator> {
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
    ) -> Vec<Lexed, __RustyLRAllocator> {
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
    ) -> Vec<IdentOrLiteral, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant21(value) = slot else { unreachable!() };
        value
    }
    ///Rule -> ident RuleType colon RuleLines semicolon
    #[inline]
    fn reduce_Rule_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_colon = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 1);
        let mut RuleLines = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut RuleType = Self::__take__variant2::<false>(__data_stack);
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("Rule-Ident");
                };
                if let Some(first) = RuleLines.first_mut() {
                    first.separator_location = __rustylr_location_colon;
                }
                RuleDefArgs {
                    name: Located::new(ident.to_string(), __rustylr_location_ident),
                    typename: RuleType.map(|t| t.stream()),
                    rule_lines: RuleLines,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_colon = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut RuleLines = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut RuleType = Self::__take__variant2::<false>(__data_stack);
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("Rule-Ident");
                };
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected semicolon or rule alternative".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#production-rules"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                if let Some(first) = RuleLines.first_mut() {
                    first.separator_location = __rustylr_location_colon;
                }
                RuleDefArgs {
                    name: Located::new(ident.to_string(), __rustylr_location_ident),
                    typename: RuleType.map(|t| t.stream()),
                    rule_lines: RuleLines,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut parengroup = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ None })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///RuleLines -> RuleLines pipe RuleLine
    #[inline]
    fn reduce_RuleLines_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_pipe = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut RuleLine = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut RuleLines = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                RuleLine.separator_location = __rustylr_location_pipe;
                RuleLines.push(RuleLine);
                RuleLines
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut RuleLine = Self::__take__variant4::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ vec![RuleLine] })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///RuleLine -> MappedSymbol* PrecDef* Action
    #[inline]
    fn reduce_RuleLine_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant15(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant14(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut Action = Self::__take__variant2::<false>(__data_stack);
        let mut PrecDef = Self::__take__variant15::<false>(__data_stack);
        let mut MappedSymbol = Self::__take__variant14::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                RuleLineArgs {
                    tokens: MappedSymbol.into_iter().collect(),
                    reduce_action: Action.map(|action| action.to_token_stream()),
                    separator_location: Location::default(),
                    precs: PrecDef.into_iter().collect(),
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant12(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut IdentOrLiteral = Self::__take__variant12::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ PrecDPrecArgs::Prec(IdentOrLiteral) })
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
    ///PrecDef -> percent prec error
    #[inline]
    fn reduce_PrecDef_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected <ident> to token or <literal>".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                PrecDPrecArgs::None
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_int_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut int_literal = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::IntLiteral(i) = int_literal else {
                    unreachable!("PrecDPrecArgs-DPrec");
                };
                PrecDPrecArgs::DPrec(Located::new(i, __rustylr_location_int_literal))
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected integer literal".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#rule-priority"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                PrecDPrecArgs::None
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected %prec or %dprec".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                PrecDPrecArgs::None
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ (None, Pattern) })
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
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
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut Pattern = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("Token-Ident");
                };
                (
                    Some(Located::new(ident.to_string(), __rustylr_location_ident)),
                    Pattern,
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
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
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("Token-Ident");
                };
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected pattern after symbol binding".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                (
                    Some(Located::new(ident.to_string(), __rustylr_location_ident)),
                    PatternArgs::Ident(Default::default()),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("TerminalSetItem-Range1");
                };
                TerminalSetItem::Terminal(
                    Located::new(ident.to_string(), __rustylr_location_ident),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(first) = first else {
                    unreachable!("TerminalSetItem-Range1");
                };
                let Lexed::Ident(last) = last else {
                    unreachable!("TerminalSetItem-Range3");
                };
                TerminalSetItem::Range(
                    Located::new(first.to_string(), __rustylr_location_first),
                    Located::new(last.to_string(), __rustylr_location_last),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected ident for terminal set".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                TerminalSetItem::Terminal(Default::default())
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_char_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut char_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::CharLiteral(ch) = char_literal else {
                    unreachable!("TerminalSetItem-CharLiteral1");
                };
                TerminalSetItem::Char(
                    Located::new(ch.value(), __rustylr_location_char_literal),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::CharLiteral(first) = first else {
                    unreachable!("TerminalSetItem-CharLiteral2");
                };
                let Lexed::CharLiteral(last) = last else {
                    unreachable!("TerminalSetItem-CharLiteral3");
                };
                TerminalSetItem::CharRange(
                    Located::new(first.value(), __rustylr_location_first),
                    Located::new(last.value(), __rustylr_location_last),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected char literal for terminal set".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                TerminalSetItem::Terminal(Default::default())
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_byte_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut byte_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::ByteLiteral(b) = byte_literal else {
                    unreachable!("TerminalSetItem-ByteLiteral1");
                };
                TerminalSetItem::Byte(
                    Located::new(b.value(), __rustylr_location_byte_literal),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::ByteLiteral(first) = first else {
                    unreachable!("TerminalSetItem-ByteLiteral2");
                };
                let Lexed::ByteLiteral(last) = last else {
                    unreachable!("TerminalSetItem-ByteLiteral3");
                };
                TerminalSetItem::ByteRange(
                    Located::new(first.value(), __rustylr_location_first),
                    Located::new(last.value(), __rustylr_location_last),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected byte literal for terminal set".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                TerminalSetItem::Terminal(Default::default())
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_rbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_lbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 1);
        let mut TerminalSetItem = Self::__take__variant17::<false>(__data_stack);
        let mut caret = Self::__take__variant16::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                TerminalSet {
                    negate: caret.is_some(),
                    items: TerminalSetItem.into_iter().collect(),
                    open_location: __rustylr_location_lbracket,
                    close_location: __rustylr_location_rbracket,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_rbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_lbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut caret = Self::__take__variant16::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected terminal set item".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                TerminalSet {
                    negate: caret.is_some(),
                    items: vec![],
                    open_location: __rustylr_location_lbracket,
                    close_location: __rustylr_location_rbracket,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_dot = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let span = __rustylr_location_dot;
                TerminalSet {
                    negate: true,
                    items: vec![],
                    open_location: span.clone(),
                    close_location: span,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("Pattern-Ident");
                };
                PatternArgs::Ident(
                    Located::new(ident.to_string(), __rustylr_location_ident),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
        let mut __rustylr_location_bounds = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut bounds = Self::__take__terminals::<false>(__data_stack);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Bounds(_, counts) = bounds else { unreachable!() };
                Pattern.counted(counts, false, __rustylr_location_bounds, data)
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_bounds = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut bounds = Self::__take__terminals::<false>(__data_stack);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Bounds(_, counts) = bounds else { unreachable!() };
                Pattern
                    .counted(
                        counts,
                        true,
                        __rustylr_location_bounds.merge(&__rustylr_location_question),
                        data,
                    )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
        let mut __rustylr_location_plus = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut plus = Self::__take__terminals::<false>(__data_stack);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Plus(plus) = plus else {
                    unreachable!("Pattern-Plus");
                };
                PatternArgs::Plus {
                    base: Box::new(Pattern),
                    lazy: false,
                    op_location: __rustylr_location_plus,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_plus = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                PatternArgs::Plus {
                    base: Box::new(Pattern),
                    lazy: true,
                    op_location: __rustylr_location_plus
                        .merge(&__rustylr_location_question),
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_star = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                PatternArgs::Star {
                    base: Box::new(Pattern),
                    lazy: false,
                    op_location: __rustylr_location_star,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_star = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                PatternArgs::Star {
                    base: Box::new(Pattern),
                    lazy: true,
                    op_location: __rustylr_location_star
                        .merge(&__rustylr_location_question),
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                PatternArgs::Question {
                    base: Box::new(Pattern),
                    lazy: false,
                    op_location: __rustylr_location_question,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_q2 = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_q1 = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                PatternArgs::Question {
                    base: Box::new(Pattern),
                    lazy: true,
                    op_location: __rustylr_location_q1.merge(&__rustylr_location_q2),
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_exclamation = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut Pattern = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                PatternArgs::Exclamation {
                    base: Box::new(Pattern),
                    op_location: __rustylr_location_exclamation,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant8(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut TerminalSet = Self::__take__variant8::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ PatternArgs::TerminalSet(TerminalSet) })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///Pattern -> lparen $sep(Pattern*, pipe, +) rparen
    #[inline]
    fn reduce_Pattern_11(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant19(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_rparen = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_lparen = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 1);
        let mut Pattern = Self::__take__variant19::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                PatternArgs::Group {
                    alternatives: Pattern
                        .into_iter()
                        .map(|items| items.into_iter().collect())
                        .collect(),
                    open_location: __rustylr_location_lparen,
                    close_location: __rustylr_location_rparen,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "syntax error when parsing GROUP".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                PatternArgs::Ident(Default::default())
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_byte_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut byte_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::ByteLiteral(b) = byte_literal else {
                    unreachable!("Pattern-ByteLiteral");
                };
                PatternArgs::Byte(
                    Located::new(b.value(), __rustylr_location_byte_literal),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_byte_str_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut byte_str_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::ByteStrLiteral(b) = byte_str_literal else {
                    unreachable!("Pattern-ByteStringLiteral");
                };
                PatternArgs::ByteString(
                    Located::new(b.value(), __rustylr_location_byte_str_literal),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_char_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut char_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::CharLiteral(c) = char_literal else {
                    unreachable!("Pattern-CharLiteral");
                };
                PatternArgs::Char(
                    Located::new(c.value(), __rustylr_location_char_literal),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_str_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut str_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::StrLiteral(s) = str_literal else {
                    unreachable!("Pattern-StringLiteral");
                };
                PatternArgs::String(
                    Located::new(s.value(), __rustylr_location_str_literal),
                )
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut p2 = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut p1 = Self::__take__variant9::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                PatternArgs::Minus {
                    base: Box::new(p1),
                    exclude: Box::new(p2),
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut SepOptions = Self::__take__variant10::<false>(__data_stack);
        let mut del = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut base = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("Pattern-Sep-Ident");
                };
                if ident != "sep" {
                    data.error_recovered
                        .push(RecoveredError {
                            message: "Expected $sep".to_string(),
                            link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                                .to_string(),
                            location: __rustylr_location_ident,
                        });
                }
                let (at_least_one, lazy, trailing) = SepOptions;
                PatternArgs::Sep {
                    base: Box::new(base),
                    delimiter: Box::new(del),
                    at_least_one,
                    lazy,
                    trailing,
                    location: *__rustylr_location0,
                }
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ (false, false, None) })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant10(__res);
        Ok(())
    }
    ///SepOptions -> comma ident
    #[inline]
    fn reduce_SepOptions_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
        let mut __rustylr_location_1 = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_data_1 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_data_1 = Self::custom_reduce_action_0(
                __rustylr_data_1,
                __rustylr_location_1,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        let mut SepTrailing = __rustylr_data_1;
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ (false, false, SepTrailing) })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant10(__res))?;
        Ok(())
    }
    ///SepOptions -> comma SepQuantifier
    #[inline]
    fn reduce_SepOptions_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant11(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut SepQuantifier = Self::__take__variant11::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ (SepQuantifier.0, SepQuantifier.1, None) })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant10(__res))?;
        Ok(())
    }
    ///SepOptions -> comma SepQuantifier comma ident
    #[inline]
    fn reduce_SepOptions_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__variant11(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_3 = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_3 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut SepQuantifier = Self::__take__variant11::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_data_3 = Self::custom_reduce_action_0(
                __rustylr_data_3,
                __rustylr_location_3,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        let mut SepTrailing = __rustylr_data_3;
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ (SepQuantifier.0, SepQuantifier.1, SepTrailing) })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant10(__res))?;
        Ok(())
    }
    ///SepOptions -> error
    #[inline]
    fn reduce_SepOptions_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Unexpected $sep arguments".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#repetition-and-lists"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                (false, false, None)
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected '+', '+?', '*', '*?', or 'trailing'"
                            .to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#repetition-and-lists"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                (false, false, None)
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant11(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut SepQuantifier = Self::__take__variant11::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected 'trailing' after the $sep quantifier"
                            .to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#repetition-and-lists"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                (SepQuantifier.0, SepQuantifier.1, None)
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
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut question = Self::__take__variant16::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ (true, question.is_some()) })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant11(__res))?;
        Ok(())
    }
    ///SepQuantifier -> star question?
    #[inline]
    fn reduce_SepQuantifier_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut question = Self::__take__variant16::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ (false, question.is_some()) })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant11(__res))?;
        Ok(())
    }
    ///Action -> bracegroup
    #[inline]
    fn reduce_Action_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut bracegroup = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::BraceGroup(bracegroup) = bracegroup else {
                    unreachable!("Action0");
                };
                Some(bracegroup)
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///Action -> error
    #[inline]
    fn reduce_Action_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected reduce action block or rule terminator"
                            .to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#reduceaction-optional"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                None
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///Action ->
    #[inline]
    fn reduce_Action_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ None })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///IdentOrLiteral -> ident
    #[inline]
    fn reduce_IdentOrLiteral_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("IdentOrLiteral-Ident");
                };
                IdentOrLiteral::Ident(
                    Located::new(ident.to_string(), __rustylr_location_ident),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant12(__res);
        Ok(())
    }
    ///IdentOrLiteral -> byte_literal
    #[inline]
    fn reduce_IdentOrLiteral_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_byte_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut byte_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::ByteLiteral(b) = byte_literal else {
                    unreachable!("IdentOrLiteral-ByteLiteral");
                };
                IdentOrLiteral::Byte(
                    Located::new(b.value(), __rustylr_location_byte_literal),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant12(__res);
        Ok(())
    }
    ///IdentOrLiteral -> char_literal
    #[inline]
    fn reduce_IdentOrLiteral_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_char_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut char_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::CharLiteral(c) = char_literal else {
                    unreachable!("IdentOrLiteral-CharLiteral");
                };
                IdentOrLiteral::Char(
                    Located::new(c.value(), __rustylr_location_char_literal),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant12(__res);
        Ok(())
    }
    ///AllowTarget -> ident
    #[inline]
    fn reduce_AllowTarget_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut ident = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("AllowTarget-Ident");
                };
                AllowTarget::Ident(
                    Located::new(ident.to_string(), __rustylr_location_ident),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant13(__res);
        Ok(())
    }
    ///AllowTarget -> dollar
    #[inline]
    fn reduce_AllowTarget_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_dollar = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                AllowTarget::Ident(
                    Located::new("$".to_string(), __rustylr_location_dollar),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant13(__res))?;
        Ok(())
    }
    ///AllowTarget -> byte_literal
    #[inline]
    fn reduce_AllowTarget_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_byte_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut byte_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::ByteLiteral(b) = byte_literal else {
                    unreachable!("AllowTarget-ByteLiteral");
                };
                AllowTarget::Byte(
                    Located::new(b.value(), __rustylr_location_byte_literal),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant13(__res);
        Ok(())
    }
    ///AllowTarget -> char_literal
    #[inline]
    fn reduce_AllowTarget_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __rustylr_location_char_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut char_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::CharLiteral(c) = char_literal else {
                    unreachable!("AllowTarget-CharLiteral");
                };
                AllowTarget::Char(
                    Located::new(c.value(), __rustylr_location_char_literal),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant13(__res);
        Ok(())
    }
    ///AllowTarget -> char_literal minus char_literal
    #[inline]
    fn reduce_AllowTarget_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::CharLiteral(first) = first else {
                    unreachable!("AllowTarget-CharLiteralRange1");
                };
                let Lexed::CharLiteral(last) = last else {
                    unreachable!("AllowTarget-CharLiteralRange2");
                };
                AllowTarget::CharRange(
                    Located::new(first.value(), __rustylr_location_first),
                    Located::new(last.value(), __rustylr_location_last),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant13(__res);
        Ok(())
    }
    ///AllowTarget -> byte_literal minus byte_literal
    #[inline]
    fn reduce_AllowTarget_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::ByteLiteral(first) = first else {
                    unreachable!("AllowTarget-ByteLiteralRange1");
                };
                let Lexed::ByteLiteral(last) = last else {
                    unreachable!("AllowTarget-ByteLiteralRange2");
                };
                AllowTarget::ByteRange(
                    Located::new(first.value(), __rustylr_location_first),
                    Located::new(last.value(), __rustylr_location_last),
                )
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant13(__res);
        Ok(())
    }
    ///AllowTarget -> TerminalSet
    #[inline]
    fn reduce_AllowTarget_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant8(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut TerminalSet = Self::__take__variant8::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({ AllowTarget::TerminalSet(TerminalSet) })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant13(__res);
        Ok(())
    }
    ///Directive -> percent token ident [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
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
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_3 = Self::__take__variant20::<false>(__data_stack);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_3 = Self::custom_reduce_action_1(
                __rustylr_data_3,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        let mut RustCode = __rustylr_data_3;
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("TokenDef-Ident");
                };
                data.terminals
                    .push((
                        Located::new(ident.to_string(), __rustylr_location_ident),
                        RustCode,
                    ));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent token ident semicolon
    #[inline]
    fn reduce_Directive_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected token definition".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#token-definition-must-defined"
                            .to_string(),
                        location: __rustylr_location_ident,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent token error semicolon
    #[inline]
    fn reduce_Directive_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected token name".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#token-definition-must-defined"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent merge ident Action semicolon
    #[inline]
    fn reduce_Directive_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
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
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut Action = Self::__take__variant2::<false>(__data_stack);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else { unreachable!() };
                data.merges
                    .push((
                        Located::new(ident.to_string(), __rustylr_location_ident),
                        Action.map(|group| group.into_token_stream()),
                    ));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent merge error semicolon
    #[inline]
    fn reduce_Directive_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected a nonterminal after %merge".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#merge"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent start ident semicolon
    #[inline]
    fn reduce_Directive_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("StartDef-Ident");
                };
                data.start_rule_name
                    .push(Located::new(ident.to_string(), __rustylr_location_ident));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent start error semicolon
    #[inline]
    fn reduce_Directive_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected start rule name".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#start-symbol-must-defined"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent tokentype [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_7(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_tokentype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_2 = Self::__take__variant20::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_1(
                __rustylr_data_2,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        let mut RustCode = __rustylr_data_2;
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.token_typename.push((__rustylr_location_tokentype, RustCode));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent tokentype semicolon
    #[inline]
    fn reduce_Directive_8(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_tokentype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected token type definition".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#token-type-must-defined"
                            .to_string(),
                        location: __rustylr_location_tokentype,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent userdata [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_9(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_userdata = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_2 = Self::__take__variant20::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_1(
                __rustylr_data_2,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        let mut RustCode = __rustylr_data_2;
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.userdata_typename.push((__rustylr_location_userdata, RustCode));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent userdata semicolon
    #[inline]
    fn reduce_Directive_10(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_userdata = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected userdata definition".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#userdata-type-optional"
                            .to_string(),
                        location: __rustylr_location_userdata,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent left IdentOrLiteral+ semicolon
    #[inline]
    fn reduce_Directive_11(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant21(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_left = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut IdentOrLiteral = Self::__take__variant21::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.precedences
                    .push((
                        __rustylr_location_left,
                        Some(Associativity::Left),
                        IdentOrLiteral.into_iter().collect(),
                    ));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent left error semicolon
    #[inline]
    fn reduce_Directive_12(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected <ident> to token or <literal>".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent right IdentOrLiteral+ semicolon
    #[inline]
    fn reduce_Directive_13(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant21(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_right = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut IdentOrLiteral = Self::__take__variant21::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.precedences
                    .push((
                        __rustylr_location_right,
                        Some(Associativity::Right),
                        IdentOrLiteral.into_iter().collect(),
                    ));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent right error semicolon
    #[inline]
    fn reduce_Directive_14(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected <ident> to token or <literal>".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent precedence IdentOrLiteral+ semicolon
    #[inline]
    fn reduce_Directive_15(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant21(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_precedence = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut IdentOrLiteral = Self::__take__variant21::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.precedences
                    .push((
                        __rustylr_location_precedence,
                        None,
                        IdentOrLiteral.into_iter().collect(),
                    ));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent precedence error semicolon
    #[inline]
    fn reduce_Directive_16(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected <ident> to token or <literal>".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent errortype [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_17(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_errortype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_2 = Self::__take__variant20::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_1(
                __rustylr_data_2,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        let mut RustCode = __rustylr_data_2;
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_typename.push((__rustylr_location_errortype, RustCode));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent errortype semicolon
    #[inline]
    fn reduce_Directive_18(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_errortype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected error type definition".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#error-type-optional"
                            .to_string(),
                        location: __rustylr_location_errortype,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent moduleprefix [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_19(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_moduleprefix = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_2 = Self::__take__variant20::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_1(
                __rustylr_data_2,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        let mut RustCode = __rustylr_data_2;
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.module_prefix.push((__rustylr_location_moduleprefix, RustCode));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent moduleprefix semicolon
    #[inline]
    fn reduce_Directive_20(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_moduleprefix = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected moduleprefix definition".to_string(),
                        link: "This is hidden directive, user must not use this explicitly"
                            .to_string(),
                        location: __rustylr_location_moduleprefix,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent lalr semicolon
    #[inline]
    fn reduce_Directive_21(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut lalr = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.lalr = true;
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent lalr error semicolon
    #[inline]
    fn reduce_Directive_22(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected semicolon".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#lalr-parser-generation"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent optimize ident semicolon
    #[inline]
    fn reduce_Directive_23(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("OptimizeDef-Ident")
                };
                match ident.to_string().parse() {
                    Ok(level) => data.optimization = level,
                    Err(_) => {
                        data.error_recovered
                            .push(RecoveredError {
                                message: "Expected none, balanced, speed or size after %optimize"
                                    .to_string(),
                                link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#optimization-levels"
                                    .to_string(),
                                location: __rustylr_location_ident,
                            })
                    }
                }
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent optimize error semicolon
    #[inline]
    fn reduce_Directive_24(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected none, balanced, speed or size after %optimize"
                            .to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#optimization-levels"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent location [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_25(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_location = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_2 = Self::__take__variant20::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_1(
                __rustylr_data_2,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        let mut RustCode = __rustylr_data_2;
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.location_typename.push((__rustylr_location_location, RustCode));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent location semicolon
    #[inline]
    fn reduce_Directive_26(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_location = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut location = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected location type definition".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#location-tracking"
                            .to_string(),
                        location: __rustylr_location_location,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent deny ident semicolon
    #[inline]
    fn reduce_Directive_27(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else { unreachable!("DenyDef-Ident") };
                match ident.to_string().as_str() {
                    "conflicts" => data.deny_conflicts = true,
                    "ambiguity" => data.deny_ambiguity = true,
                    _ => {
                        data.error_recovered
                            .push(RecoveredError {
                                message: "Expected conflicts or ambiguity after %deny"
                                    .to_string(),
                                link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                                    .to_string(),
                                location: __rustylr_location_ident,
                            })
                    }
                }
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent deny error semicolon
    #[inline]
    fn reduce_Directive_28(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected conflicts or ambiguity after %deny"
                            .to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent allow ident semicolon
    #[inline]
    fn reduce_Directive_29(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("AllowDef-Ident");
                };
                data.allowed_diagnostics
                    .push((
                        Located::new(ident.to_string(), __rustylr_location_ident),
                        None,
                    ));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent allow ident lparen AllowTarget rparen semicolon
    #[inline]
    fn reduce_Directive_30(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant13(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut AllowTarget = Self::__take__variant13::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                let Lexed::Ident(ident) = ident else {
                    unreachable!("AllowDef-Ident");
                };
                data.allowed_diagnostics
                    .push((
                        Located::new(ident.to_string(), __rustylr_location_ident),
                        Some(AllowTarget),
                    ));
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent allow ident lparen error rparen semicolon
    #[inline]
    fn reduce_Directive_31(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 7);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected diagnostic suppression target".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent allow error semicolon
    #[inline]
    fn reduce_Directive_32(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected diagnostic name".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent ident semicolon
    #[inline]
    fn reduce_Directive_33(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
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
                data.error_recovered
                    .push(RecoveredError {
                        message,
                        link: format!(
                            "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#{}",
                            section
                        ),
                        location: __rustylr_location_ident,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///Directive -> percent error semicolon
    #[inline]
    fn reduce_Directive_34(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected directive, e.g. %token, %start, ..."
                            .to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#syntax"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::Empty)?;
        Ok(())
    }
    ///GrammarLine -> Rule
    #[inline]
    fn reduce_GrammarLine_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut Rule = Self::__take__variant1::<true>(__data_stack);
        (|| -> Result<_, ::rusty_lr_core::DefaultReduceActionError> {
            Ok({
                data.rules.push(Rule);
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        Ok(())
    }
    ///MappedSymbol+ -> MappedSymbol
    #[inline]
    fn reduce__MappedSymbolPlusInner19_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant14(__res);
        Ok(())
    }
    ///MappedSymbol+ -> MappedSymbol+ MappedSymbol
    #[inline]
    fn reduce__MappedSymbolPlusInner19_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant14(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant6::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant14(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///MappedSymbol* ->
    #[inline]
    fn reduce__MappedSymbolStar20_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr_core::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant14(__res))?;
        Ok(())
    }
    ///PrecDef+ -> PrecDef
    #[inline]
    fn reduce__PrecDefPlusInner21_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant5(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant15(__res);
        Ok(())
    }
    ///PrecDef+ -> PrecDef+ PrecDef
    #[inline]
    fn reduce__PrecDefPlusInner21_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant15(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant5::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant15(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///PrecDef* ->
    #[inline]
    fn reduce__PrecDefStar22_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr_core::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant15(__res))?;
        Ok(())
    }
    ///caret? -> caret
    #[inline]
    fn reduce__caretQuestion23_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant16(__res);
        Ok(())
    }
    ///caret? ->
    #[inline]
    fn reduce__caretQuestion23_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant16(__res))?;
        Ok(())
    }
    ///TerminalSetItem+ -> TerminalSetItem
    #[inline]
    fn reduce__TerminalSetItemPlusInner24_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant7(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///TerminalSetItem+ -> TerminalSetItem+ TerminalSetItem
    #[inline]
    fn reduce__TerminalSetItemPlusInner24_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant7::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant17(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///TerminalSetItem* ->
    #[inline]
    fn reduce__TerminalSetItemStar25_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr_core::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant17(__res))?;
        Ok(())
    }
    ///Pattern+ -> Pattern
    #[inline]
    fn reduce__PatternPlusInner26_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant9::<true>(__data_stack);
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
    ///Pattern+ -> Pattern+ Pattern
    #[inline]
    fn reduce__PatternPlusInner26_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant9::<false>(__data_stack);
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
    ///Pattern* ->
    #[inline]
    fn reduce__PatternStar27_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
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
    ///$sep(Pattern*, pipe, +) -> Pattern*
    #[inline]
    fn reduce___PatternStar27SepPlusInner28_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant18::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant19(__res);
        Ok(())
    }
    ///$sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +) pipe Pattern*
    #[inline]
    fn reduce___PatternStar27SepPlusInner28_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant19(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant18::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant19(__rustylr_items) => __rustylr_items.push_value(__token1)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///question? -> question
    #[inline]
    fn reduce__questionQuestion31_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant16(__res);
        Ok(())
    }
    ///question? ->
    #[inline]
    fn reduce__questionQuestion31_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant16(__res))?;
        Ok(())
    }
    ///[^semicolon]+ -> [^semicolon]
    #[inline]
    fn reduce___TermSet32PlusInner33_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant20(__res);
        Ok(())
    }
    ///[^semicolon]+ -> [^semicolon]+ [^semicolon]
    #[inline]
    fn reduce___TermSet32PlusInner33_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant20(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__terminals::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant20(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///IdentOrLiteral+ -> IdentOrLiteral
    #[inline]
    fn reduce__IdentOrLiteralPlusInner35_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant12(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant12::<true>(__data_stack);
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
    ///IdentOrLiteral+ -> IdentOrLiteral+ IdentOrLiteral
    #[inline]
    fn reduce__IdentOrLiteralPlusInner35_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<Location, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<
        (),
        ::rusty_lr_core::parser::Failure<::rusty_lr_core::DefaultReduceActionError>,
    > {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant12(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant21(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant12::<false>(__data_stack);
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
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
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
                            |__item| Ok((
                                match &(__item).0 {
                                    Some(__item) => {
                                        Some(
                                            (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                                .copy_value()?,
                                        )
                                    }
                                    None => None,
                                },
                                (&::rusty_lr_core::parser::allocation::Leaf(&(__item).1))
                                    .copy_value()?,
                            )),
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
                    Self::__variant10((
                        (&::rusty_lr_core::parser::allocation::Leaf(&(__value).0))
                            .copy_value()?,
                        (&::rusty_lr_core::parser::allocation::Leaf(&(__value).1))
                            .copy_value()?,
                        match &(__value).2 {
                            Some(__item) => {
                                Some(
                                    (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                        .copy_value()?,
                                )
                            }
                            None => None,
                        },
                    ))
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
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok((
                                match &(__item).0 {
                                    Some(__item) => {
                                        Some(
                                            (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                                .copy_value()?,
                                        )
                                    }
                                    None => None,
                                },
                                (&::rusty_lr_core::parser::allocation::Leaf(&(__item).1))
                                    .copy_value()?,
                            )),
                        )?,
                    )
                }
                Self::__variant15(__value) => {
                    Self::__variant15(
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant16(__value) => {
                    Self::__variant16(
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
                Self::__variant17(__value) => {
                    Self::__variant17(
                        ::rusty_lr_core::parser::allocation::copy_list(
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
                Self::__variant20(__value) => {
                    Self::__variant20(
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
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
                Self::Empty => Self::Empty,
                Self::__Allocator(never, _) => match *never {}
            },
        )
    }
    type Term = Lexed;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr_core::DefaultReduceActionError;
    type UserData = GrammarArgs;
    type Location = Location;
    const ELIDE_NOOP_LOCATION_STACK: bool = <Location as ::rusty_lr_core::Location>::IS_NOOP;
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
        location_stack: &mut Vec<Location, __RustyLRAllocator>,
        push_data: bool,
        rule_index: usize,
        lookahead: &::rusty_lr_core::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), ::rusty_lr_core::parser::Failure<Self::ReduceActionError>> {
        match rule_index {
            0usize => {
                Self::reduce_Rule_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            1usize => {
                Self::reduce_Rule_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_RuleType_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::reduce_RuleType_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_RuleLines_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_RuleLines_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_RuleLine_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_PrecDef_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            8usize => {
                Self::reduce_PrecDef_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            9usize => {
                Self::reduce_PrecDef_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            10usize => {
                Self::reduce_PrecDef_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce_PrecDef_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize => {
                Self::reduce_MappedSymbol_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce_MappedSymbol_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce_MappedSymbol_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            15usize => {
                Self::reduce_TerminalSetItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            16usize => {
                Self::reduce_TerminalSetItem_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            17usize => {
                Self::reduce_TerminalSetItem_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            18usize => {
                Self::reduce_TerminalSetItem_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            19usize => {
                Self::reduce_TerminalSetItem_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            20usize => {
                Self::reduce_TerminalSetItem_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            21usize => {
                Self::reduce_TerminalSetItem_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            22usize => {
                Self::reduce_TerminalSetItem_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            23usize => {
                Self::reduce_TerminalSetItem_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            24usize => {
                Self::reduce_TerminalSet_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            25usize => {
                Self::reduce_TerminalSet_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            26usize => {
                Self::reduce_TerminalSet_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            27usize => {
                Self::reduce_Pattern_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            28usize => {
                Self::reduce_Pattern_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            29usize => {
                Self::reduce_Pattern_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            30usize => {
                Self::reduce_Pattern_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            31usize => {
                Self::reduce_Pattern_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            32usize => {
                Self::reduce_Pattern_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            33usize => {
                Self::reduce_Pattern_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            34usize => {
                Self::reduce_Pattern_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            35usize => {
                Self::reduce_Pattern_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            36usize => {
                Self::reduce_Pattern_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            37usize => {
                Self::reduce_Pattern_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            38usize => {
                Self::reduce_Pattern_11(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            39usize => {
                Self::reduce_Pattern_12(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            40usize => {
                Self::reduce_Pattern_13(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            41usize => {
                Self::reduce_Pattern_14(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            42usize => {
                Self::reduce_Pattern_15(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            43usize => {
                Self::reduce_Pattern_16(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            44usize => {
                Self::reduce_Pattern_17(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            45usize => {
                Self::reduce_Pattern_18(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            46usize => {
                Self::reduce_SepOptions_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            47usize => {
                Self::reduce_SepOptions_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            48usize => {
                Self::reduce_SepOptions_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            49usize => {
                Self::reduce_SepOptions_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            50usize => {
                Self::reduce_SepOptions_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            51usize => {
                Self::reduce_SepOptions_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce_SepOptions_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            53usize => {
                Self::reduce_SepQuantifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            54usize => {
                Self::reduce_SepQuantifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            55usize => {
                Self::reduce_Action_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce_Action_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            57usize => {
                Self::reduce_Action_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            58usize => {
                Self::reduce_IdentOrLiteral_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            59usize => {
                Self::reduce_IdentOrLiteral_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            60usize => {
                Self::reduce_IdentOrLiteral_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            61usize => {
                Self::reduce_AllowTarget_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            62usize => {
                Self::reduce_AllowTarget_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            63usize => {
                Self::reduce_AllowTarget_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            64usize => {
                Self::reduce_AllowTarget_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            65usize => {
                Self::reduce_AllowTarget_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            66usize => {
                Self::reduce_AllowTarget_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            67usize => {
                Self::reduce_AllowTarget_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            68usize => {
                Self::reduce_Directive_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            69usize => {
                Self::reduce_Directive_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            70usize => {
                Self::reduce_Directive_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            71usize => {
                Self::reduce_Directive_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            72usize => {
                Self::reduce_Directive_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            73usize => {
                Self::reduce_Directive_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            74usize => {
                Self::reduce_Directive_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            75usize => {
                Self::reduce_Directive_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            76usize => {
                Self::reduce_Directive_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            77usize => {
                Self::reduce_Directive_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            78usize => {
                Self::reduce_Directive_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            79usize => {
                Self::reduce_Directive_11(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            80usize => {
                Self::reduce_Directive_12(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            81usize => {
                Self::reduce_Directive_13(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            82usize => {
                Self::reduce_Directive_14(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            83usize => {
                Self::reduce_Directive_15(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            84usize => {
                Self::reduce_Directive_16(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            85usize => {
                Self::reduce_Directive_17(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            86usize => {
                Self::reduce_Directive_18(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            87usize => {
                Self::reduce_Directive_19(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            88usize => {
                Self::reduce_Directive_20(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            89usize => {
                Self::reduce_Directive_21(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            90usize => {
                Self::reduce_Directive_22(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            91usize => {
                Self::reduce_Directive_23(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            92usize => {
                Self::reduce_Directive_24(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            93usize => {
                Self::reduce_Directive_25(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            94usize => {
                Self::reduce_Directive_26(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            95usize => {
                Self::reduce_Directive_27(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            96usize => {
                Self::reduce_Directive_28(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            97usize => {
                Self::reduce_Directive_29(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            98usize => {
                Self::reduce_Directive_30(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            99usize => {
                Self::reduce_Directive_31(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            100usize => {
                Self::reduce_Directive_32(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            101usize => {
                Self::reduce_Directive_33(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            102usize => {
                Self::reduce_Directive_34(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            103usize => {
                Self::reduce_GrammarLine_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            106usize => {
                Self::reduce__MappedSymbolPlusInner19_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            107usize => {
                Self::reduce__MappedSymbolPlusInner19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce__MappedSymbolStar20_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce__PrecDefPlusInner21_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            111usize => {
                Self::reduce__PrecDefPlusInner21_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            113usize => {
                Self::reduce__PrecDefStar22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            114usize => {
                Self::reduce__caretQuestion23_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            115usize => {
                Self::reduce__caretQuestion23_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            116usize => {
                Self::reduce__TerminalSetItemPlusInner24_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            117usize => {
                Self::reduce__TerminalSetItemPlusInner24_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            119usize => {
                Self::reduce__TerminalSetItemStar25_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            120usize => {
                Self::reduce__PatternPlusInner26_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            121usize => {
                Self::reduce__PatternPlusInner26_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            123usize => {
                Self::reduce__PatternStar27_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            124usize => {
                Self::reduce___PatternStar27SepPlusInner28_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            125usize => {
                Self::reduce___PatternStar27SepPlusInner28_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            129usize => {
                Self::reduce__questionQuestion31_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            130usize => {
                Self::reduce__questionQuestion31_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            175usize => {
                Self::reduce___TermSet32PlusInner33_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            176usize => {
                Self::reduce___TermSet32PlusInner33_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            178usize => {
                Self::reduce__IdentOrLiteralPlusInner35_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            179usize => {
                Self::reduce__IdentOrLiteralPlusInner35_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            108usize | 112usize | 118usize | 122usize | 126usize | 177usize
            | 180usize => {
                if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            128usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            127usize | 181usize => {
                if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            182usize => {
                if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                let new_len = data_stack.len() - 2usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            _ => {
                unreachable!("Invalid Rule: {}", rule_index);
            }
        }
    }
}
::rusty_lr_core::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (Lexed, "Lexed", false, & ["%tokentype",
    "[^semicolon]"]), (RuleDefArgs, "RuleDefArgs", true, & ["Rule"]), (Option < Group >,
    "Option<Group>", false, & ["Action", "RuleType"]), (Vec < RuleLineArgs >,
    "Vec<RuleLineArgs>", false, & ["RuleLines"]), (RuleLineArgs, "RuleLineArgs", true, &
    ["RuleLine"]), (PrecDPrecArgs, "PrecDPrecArgs", true, & ["PrecDef"]), ((Option <
    Located < String >>, PatternArgs), "(Option<Located<String>>, PatternArgs)", true, &
    ["MappedSymbol"]), (TerminalSetItem, "TerminalSetItem", false, &
    ["TerminalSetItem"]), (TerminalSet, "TerminalSet", false, & ["TerminalSet"]),
    (PatternArgs, "PatternArgs", false, & ["Pattern"]), ((bool, bool, Option < Location
    >), "(bool, bool, Option<Location>)", false, & ["SepOptions"]), ((bool, bool),
    "(bool, bool)", false, & ["SepQuantifier"]), (IdentOrLiteral, "IdentOrLiteral",
    false, & ["IdentOrLiteral"]), (AllowTarget, "AllowTarget", false, & ["AllowTarget"]),
    (Vec < (Option < Located < String >>, PatternArgs), __RustyLRAllocator >,
    "Vec<(Option<Located<String>>, PatternArgs), $allocator>", false, & ["MappedSymbol*",
    "MappedSymbol+"]), (Vec < PrecDPrecArgs, __RustyLRAllocator >,
    "Vec<PrecDPrecArgs, $allocator>", false, & ["PrecDef*", "PrecDef+"]), (Option < Lexed
    >, "Option<Lexed>", false, & ["caret?", "question?"]), (Vec < TerminalSetItem,
    __RustyLRAllocator >, "Vec<TerminalSetItem, $allocator>", false, &
    ["TerminalSetItem*", "TerminalSetItem+"]), (Vec < PatternArgs, __RustyLRAllocator >,
    "Vec<PatternArgs, $allocator>", false, & ["Pattern*", "Pattern+"]), (Vec < Vec <
    PatternArgs, __RustyLRAllocator >, __RustyLRAllocator >,
    "Vec<Vec<PatternArgs, $allocator>, $allocator>", false, &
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
            9, 10, 10, 11, 11, 11, 12, 12, 12, 13, 13, 13, 13, 13, 13, 13, 14, 14, 14,
            14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14,
            14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 14, 15, 15, 16, 17, 17, 18,
            18, 19, 19, 20, 20, 21, 21, 22, 22, 23, 23, 24, 24, 25, 25, 26, 26, 27, 28,
            28, 29, 29, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30,
            30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30,
            30, 30, 30, 30, 30, 30, 30, 30, 30, 31, 31, 32, 33, 33, 34, 35, 35, 36,
        ],
        rule_lengths: &[
            5, 6, 1, 0, 3, 1, 3, 3, 3, 3, 3, 2, 1, 3, 3, 1, 3, 3, 1, 3, 3, 1, 3, 3, 4, 4,
            1, 1, 2, 3, 2, 3, 2, 3, 2, 3, 2, 1, 3, 3, 1, 1, 1, 1, 3, 8, 1, 2, 2, 4, 1, 2,
            4, 2, 2, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 3, 3, 1, 5, 4, 4, 5, 4, 4, 4, 4, 3, 4,
            3, 4, 4, 4, 4, 4, 4, 4, 3, 4, 3, 3, 4, 4, 4, 4, 3, 4, 4, 4, 7, 7, 4, 3, 3, 1,
            1, 1, 1, 2, 1, 0, 1, 2, 1, 0, 1, 0, 1, 2, 1, 0, 1, 2, 1, 0, 1, 3, 1, 1, 0, 1,
            0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 2, 1, 1,
            2, 3,
        ],
        shift_term_data: &[
            2147516463, 2147549184, 3702788, 2147581967, 163842, 2147680256, 294919,
            327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075,
            229381, 2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413,
            2147975182, 524305, 557075, 2150137901, 2147745792, 294919, 327688,
            2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075, 2147745792,
            294919, 327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305,
            557075, 2148859949, 2148073478, 2148139008, 2148270091, 2148401165,
            2148532269, 688172, 2148204544, 2148237357, 819244, 2148335627, 2148368429,
            950316, 2148466701, 2148499501, 1081364, 2148139008, 2148270091, 2148401165,
            1245204, 1343497, 2148958247, 1540136, 1605673, 1671210, 2149187627, 1769516,
            2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413, 2147975182,
            524305, 557075, 1409042, 2148958247, 1540136, 1605673, 1671210, 2149187627,
            1769516, 1507369, 1572905, 1638441, 1736745, 2147745792, 294919, 327688,
            2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075, 2148958247,
            1540136, 1605673, 1671210, 2149187627, 2147745792, 294919, 327688,
            2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075, 2148958247,
            1540136, 1605673, 1671210, 2149187627, 1769516, 1966083, 2147745792, 294919,
            327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075,
            2064402, 2129929, 2148958247, 1540136, 1605673, 1671210, 2149187627, 1769516,
            2150006829, 2149646336, 2195495, 2293800, 2149842989, 2149711913, 2149711913,
            2424841, 2149941248, 2149974061, 2588690, 2148958247, 1540136, 1605673,
            1671210, 2149187627, 1769516, 2752515, 3571750, 2151088173, 2147680256,
            294919, 327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305,
            557075, 2148958247, 1540136, 1605673, 1671210, 2149187627, 1769516,
            2147680256, 294919, 327688, 2147876875, 2147909644, 2147942413, 2147975182,
            524305, 557075, 2981892, 3014687, 3211298, 2150793261, 2150531072,
            2150563851, 2150596621, 2150629421, 2150727690, 2150760493, 2981892,
            2150957072, 2150989869, 3637286, 2151219200, 3801109, 4063254, 4227095,
            4554776, 4751385, 4915226, 5046299, 5177372, 5308445, 2152923166, 5570592,
            5734433, 2153381923, 6029348, 6651941, 2154299437, 3768358, 2150531072,
            2150563851, 2150596621, 2151317549, 3866662, 2150531072, 2150563851,
            2150596621, 4030502, 2150531072, 2150563851, 2150596621, 2151579693, 4128806,
            4194342, 2151743488, 2151972909, 2151809024, 2151809025, 2151809026,
            2151809027, 2151809028, 2151809029, 2151809030, 2151809031, 2151809032,
            2151809033, 2151809034, 2151809035, 2151809036, 2151809037, 2151809038,
            2151809039, 2151809040, 2151809041, 2151809042, 2151809043, 2151809044,
            2151809045, 2151809046, 2151809047, 2151809048, 2151809049, 2151809050,
            2151809051, 2151809052, 2151809053, 2151809054, 2151809055, 2151809056,
            2151809057, 2151809058, 2151809059, 2151809060, 2151809061, 4292646,
            2151809063, 2151809064, 2151809065, 2151809066, 2151809067, 2151809068,
            2151874560, 2151874561, 2151874562, 2151874563, 2151874564, 2151874565,
            2151874566, 2151874567, 2151874568, 2151874569, 2151874570, 2151874571,
            2151874572, 2151874573, 2151874574, 2151874575, 2151874576, 2151874577,
            2151874578, 2151874579, 2151874580, 2151874581, 2151874582, 2151874583,
            2151874584, 2151874585, 2151874586, 2151874587, 2151874588, 2151874589,
            2151874590, 2151874591, 2151874592, 2151874593, 2151874594, 2151874595,
            2151874596, 2151874597, 2151874599, 2151874600, 2151874601, 2151874602,
            2151874603, 2151874604, 4456486, 4522022, 2152071168, 2152169517, 2150957072,
            2150989869, 4653094, 4718630, 2152267776, 2152333357, 4816934, 4882470,
            2151809024, 2151809025, 2151809026, 2151809027, 2151809028, 2151809029,
            2151809030, 2151809031, 2151809032, 2151809033, 2151809034, 2151809035,
            2151809036, 2151809037, 2151809038, 2151809039, 2151809040, 2151809041,
            2151809042, 2151809043, 2151809044, 2151809045, 2151809046, 2151809047,
            2151809048, 2151809049, 2151809050, 2151809051, 2151809052, 2151809053,
            2151809054, 2151809055, 2151809056, 2151809057, 2151809058, 2151809059,
            2151809060, 2151809061, 4948006, 2151809063, 2151809064, 2151809065,
            2151809066, 2151809067, 2151809068, 5013542, 2151809024, 2151809025,
            2151809026, 2151809027, 2151809028, 2151809029, 2151809030, 2151809031,
            2151809032, 2151809033, 2151809034, 2151809035, 2151809036, 2151809037,
            2151809038, 2151809039, 2151809040, 2151809041, 2151809042, 2151809043,
            2151809044, 2151809045, 2151809046, 2151809047, 2151809048, 2151809049,
            2151809050, 2151809051, 2151809052, 2151809053, 2151809054, 2151809055,
            2151809056, 2151809057, 2151809058, 2151809059, 2151809060, 2151809061,
            5079078, 2151809063, 2151809064, 2151809065, 2151809066, 2151809067,
            2151809068, 5144614, 2151809024, 2151809025, 2151809026, 2151809027,
            2151809028, 2151809029, 2151809030, 2151809031, 2151809032, 2151809033,
            2151809034, 2151809035, 2151809036, 2151809037, 2151809038, 2151809039,
            2151809040, 2151809041, 2151809042, 2151809043, 2151809044, 2151809045,
            2151809046, 2151809047, 2151809048, 2151809049, 2151809050, 2151809051,
            2151809052, 2151809053, 2151809054, 2151809055, 2151809056, 2151809057,
            2151809058, 2151809059, 2151809060, 2151809061, 5210150, 2151809063,
            2151809064, 2151809065, 2151809066, 2151809067, 2151809068, 5275686,
            2151809024, 2151809025, 2151809026, 2151809027, 2151809028, 2151809029,
            2151809030, 2151809031, 2151809032, 2151809033, 2151809034, 2151809035,
            2151809036, 2151809037, 2151809038, 2151809039, 2151809040, 2151809041,
            2151809042, 2151809043, 2151809044, 2151809045, 2151809046, 2151809047,
            2151809048, 2151809049, 2151809050, 2151809051, 2151809052, 2151809053,
            2151809054, 2151809055, 2151809056, 2151809057, 2151809058, 2151809059,
            2151809060, 2151809061, 5341222, 2151809063, 2151809064, 2151809065,
            2151809066, 2151809067, 2151809068, 5406758, 5472294, 2152988717, 5537830,
            2150531072, 2150563851, 2150596621, 2153087021, 5636134, 5701670, 2153250816,
            2153316397, 5799974, 5865510, 2151809024, 2151809025, 2151809026, 2151809027,
            2151809028, 2151809029, 2151809030, 2151809031, 2151809032, 2151809033,
            2151809034, 2151809035, 2151809036, 2151809037, 2151809038, 2151809039,
            2151809040, 2151809041, 2151809042, 2151809043, 2151809044, 2151809045,
            2151809046, 2151809047, 2151809048, 2151809049, 2151809050, 2151809051,
            2151809052, 2151809053, 2151809054, 2151809055, 2151809056, 2151809057,
            2151809058, 2151809059, 2151809060, 2151809061, 5931046, 2151809063,
            2151809064, 2151809065, 2151809066, 2151809067, 2151809068, 5996582,
            2153545728, 2154070061, 6094865, 6553638, 2153611264, 294919, 6160392,
            2153676811, 2153775117, 557075, 2153873453, 6225964, 2153742347, 6324268,
            2153840653, 6619174, 2154168320, 2154233901, 6717478, 6783014, 6848550,
            2147549184, 3702788, 2154496046,
        ],
        shift_term_offsets: &[
            0, 1, 3, 4, 4, 5, 14, 15, 25, 25, 25, 25, 34, 34, 34, 34, 34, 44, 45, 45, 49,
            50, 52, 52, 52, 53, 55, 55, 55, 56, 58, 58, 58, 59, 59, 59, 62, 62, 63, 63,
            63, 70, 79, 80, 80, 86, 87, 87, 88, 88, 89, 89, 89, 90, 90, 99, 104, 113,
            119, 119, 120, 129, 129, 130, 130, 138, 142, 142, 143, 143, 143, 144, 144,
            144, 145, 147, 147, 147, 147, 148, 148, 148, 148, 154, 157, 166, 166, 166,
            172, 181, 181, 182, 185, 189, 189, 189, 189, 189, 189, 191, 191, 191, 191,
            191, 192, 192, 194, 194, 194, 194, 194, 195, 195, 195, 212, 213, 213, 217,
            218, 218, 218, 221, 221, 222, 222, 226, 227, 227, 228, 228, 230, 275, 275,
            275, 319, 319, 320, 320, 321, 321, 323, 325, 326, 326, 327, 327, 329, 330,
            330, 331, 331, 376, 376, 377, 377, 422, 422, 423, 423, 468, 468, 469, 469,
            514, 514, 515, 515, 517, 517, 518, 518, 522, 523, 523, 524, 524, 526, 527,
            527, 528, 528, 573, 573, 574, 574, 576, 578, 585, 585, 585, 586, 587, 587,
            588, 589, 589, 589, 589, 589, 589, 589, 589, 590, 590, 592, 593, 593, 594,
            594, 595, 595, 595, 597, 597, 598, 598,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2154364928, 6914062, 2154397711, 2154463248, 6979619, 2147614721, 2150203394,
            2151153667, 2150301701, 2148761607, 2150334472, 2150367249, 2150432786,
            2148761607, 2150170632, 2148761607, 2148794376, 2148761607, 2148925448,
            2149318680, 2149384217, 2149416986, 2149515291, 2148106261, 2148597766,
            2148630550, 2148696087, 2148663302, 2148761607, 2149580808, 2148761607,
            2149285896, 2148761607, 2149351432, 2148761607, 2148925448, 2149318680,
            2149482521, 2150039561, 2150105116, 2149875722, 2149744669, 2149810205,
            2150268931, 2150301701, 2148761607, 2150334472, 2150367249, 2150432786,
            2150400005, 2148761607, 2150334472, 2150825988, 2150858771, 2150924308,
            2150662156, 2150891524, 2151022603, 2151383052, 2151415841, 2151481378,
            2151448588, 2151383052, 2151415841, 2151645218, 2151809054, 2151841823,
            2151907360, 2151874590, 2152103947, 2151809054, 2151841823, 2152464416,
            2151809054, 2151841823, 2152595488, 2151809054, 2151841823, 2152726560,
            2151809054, 2151841823, 2152857632, 2151383052, 2151415841, 2153152546,
            2151809054, 2151841823, 2153447456, 2153938951, 2153971725, 2154364928,
            6914062, 2154397711, 2154430499,
        ],
        shift_nonterm_offsets: &[
            0, 0, 5, 6, 6, 6, 13, 13, 15, 15, 15, 15, 17, 17, 17, 17, 17, 23, 24, 24, 27,
            27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 28, 28, 28, 28,
            28, 28, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 32, 32, 34, 34,
            34, 34, 38, 38, 38, 38, 40, 41, 41, 42, 42, 42, 43, 43, 43, 43, 43, 43, 43,
            43, 43, 43, 43, 43, 43, 43, 49, 49, 49, 49, 52, 52, 55, 55, 56, 56, 56, 56,
            56, 56, 56, 56, 56, 56, 56, 57, 57, 58, 58, 58, 58, 58, 58, 58, 58, 58, 58,
            58, 61, 61, 61, 61, 62, 62, 62, 62, 65, 65, 65, 65, 65, 65, 68, 68, 68, 69,
            69, 69, 69, 69, 69, 69, 70, 70, 70, 70, 70, 70, 70, 70, 70, 70, 73, 73, 73,
            73, 76, 76, 76, 76, 79, 79, 79, 79, 82, 82, 82, 82, 82, 82, 82, 82, 85, 85,
            85, 85, 85, 85, 85, 85, 85, 85, 88, 88, 88, 88, 88, 88, 90, 90, 90, 90, 90,
            90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90, 90,
            90, 94, 94, 94, 94,
        ],
        reduce_data: &[
            2, 1, 3, 2, 1, 2, 3, 1, 109, 4, 1, 109, 16, 1, 109, 38, 1, 109, 45, 1, 109,
            0, 1, 27, 3, 1, 27, 4, 1, 27, 7, 1, 27, 8, 1, 27, 11, 1, 27, 12, 1, 27, 13,
            1, 27, 14, 1, 27, 16, 1, 27, 17, 1, 27, 19, 1, 27, 38, 1, 27, 39, 1, 27, 40,
            1, 27, 41, 1, 27, 42, 1, 27, 43, 1, 27, 44, 1, 27, 45, 1, 27, 0, 1, 27, 3, 1,
            27, 4, 1, 27, 7, 1, 27, 8, 1, 27, 9, 1, 27, 11, 1, 27, 12, 1, 27, 13, 1, 27,
            14, 1, 27, 16, 1, 27, 17, 1, 27, 18, 1, 27, 19, 1, 27, 38, 1, 27, 39, 1, 27,
            40, 1, 27, 41, 1, 27, 42, 1, 27, 43, 1, 27, 44, 1, 27, 45, 1, 27, 0, 1, 26,
            3, 1, 26, 4, 1, 26, 7, 1, 26, 8, 1, 26, 9, 1, 26, 11, 1, 26, 12, 1, 26, 13,
            1, 26, 14, 1, 26, 16, 1, 26, 17, 1, 26, 18, 1, 26, 19, 1, 26, 38, 1, 26, 39,
            1, 26, 40, 1, 26, 41, 1, 26, 42, 1, 26, 43, 1, 26, 44, 1, 26, 45, 1, 26, 0,
            1, 40, 3, 1, 40, 4, 1, 40, 7, 1, 40, 8, 1, 40, 9, 1, 40, 11, 1, 40, 12, 1,
            40, 13, 1, 40, 14, 1, 40, 16, 1, 40, 17, 1, 40, 18, 1, 40, 19, 1, 40, 38, 1,
            40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40, 43, 1, 40, 44, 1, 40, 45, 1,
            40, 0, 1, 41, 3, 1, 41, 4, 1, 41, 7, 1, 41, 8, 1, 41, 9, 1, 41, 11, 1, 41,
            12, 1, 41, 13, 1, 41, 14, 1, 41, 16, 1, 41, 17, 1, 41, 18, 1, 41, 19, 1, 41,
            38, 1, 41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43, 1, 41, 44, 1, 41,
            45, 1, 41, 0, 1, 42, 3, 1, 42, 4, 1, 42, 7, 1, 42, 8, 1, 42, 9, 1, 42, 11, 1,
            42, 12, 1, 42, 13, 1, 42, 14, 1, 42, 16, 1, 42, 17, 1, 42, 18, 1, 42, 19, 1,
            42, 38, 1, 42, 39, 1, 42, 40, 1, 42, 41, 1, 42, 42, 1, 42, 43, 1, 42, 44, 1,
            42, 45, 1, 42, 0, 1, 43, 3, 1, 43, 4, 1, 43, 7, 1, 43, 8, 1, 43, 9, 1, 43,
            11, 1, 43, 12, 1, 43, 13, 1, 43, 14, 1, 43, 16, 1, 43, 17, 1, 43, 18, 1, 43,
            19, 1, 43, 38, 1, 43, 39, 1, 43, 40, 1, 43, 41, 1, 43, 42, 1, 43, 43, 1, 43,
            44, 1, 43, 45, 1, 43, 3, 1, 123, 18, 1, 123, 0, 1, 115, 11, 1, 115, 13, 1,
            115, 20, 1, 115, 45, 1, 115, 0, 1, 114, 11, 1, 114, 13, 1, 114, 20, 1, 114,
            45, 1, 114, 20, 1, 119, 0, 1, 15, 11, 1, 15, 13, 1, 15, 20, 1, 15, 0, 1, 16,
            11, 1, 16, 13, 1, 16, 20, 1, 16, 0, 1, 17, 11, 1, 17, 13, 1, 17, 20, 1, 17,
            0, 1, 21, 11, 1, 21, 13, 1, 21, 20, 1, 21, 0, 1, 22, 11, 1, 22, 13, 1, 22,
            20, 1, 22, 0, 1, 23, 11, 1, 23, 13, 1, 23, 20, 1, 23, 0, 1, 18, 11, 1, 18,
            13, 1, 18, 20, 1, 18, 0, 1, 19, 11, 1, 19, 13, 1, 19, 20, 1, 19, 0, 1, 20,
            11, 1, 20, 13, 1, 20, 20, 1, 20, 0, 1, 25, 3, 1, 25, 4, 1, 25, 7, 1, 25, 8,
            1, 25, 9, 1, 25, 11, 1, 25, 12, 1, 25, 13, 1, 25, 14, 1, 25, 16, 1, 25, 17,
            1, 25, 18, 1, 25, 19, 1, 25, 38, 1, 25, 39, 1, 25, 40, 1, 25, 41, 1, 25, 42,
            1, 25, 43, 1, 25, 44, 1, 25, 45, 1, 25, 0, 1, 116, 11, 1, 116, 13, 1, 116,
            20, 1, 116, 20, 1, 118, 0, 1, 117, 11, 1, 117, 13, 1, 117, 20, 1, 117, 0, 1,
            24, 3, 1, 24, 4, 1, 24, 7, 1, 24, 8, 1, 24, 9, 1, 24, 11, 1, 24, 12, 1, 24,
            13, 1, 24, 14, 1, 24, 16, 1, 24, 17, 1, 24, 18, 1, 24, 19, 1, 24, 38, 1, 24,
            39, 1, 24, 40, 1, 24, 41, 1, 24, 42, 1, 24, 43, 1, 24, 44, 1, 24, 45, 1, 24,
            0, 1, 37, 3, 1, 37, 4, 1, 37, 7, 1, 37, 8, 1, 37, 9, 1, 37, 11, 1, 37, 12, 1,
            37, 13, 1, 37, 14, 1, 37, 16, 1, 37, 17, 1, 37, 18, 1, 37, 19, 1, 37, 38, 1,
            37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44, 1, 37, 45, 1,
            37, 0, 1, 39, 3, 1, 39, 4, 1, 39, 7, 1, 39, 8, 1, 39, 9, 1, 39, 11, 1, 39,
            12, 1, 39, 13, 1, 39, 14, 1, 39, 16, 1, 39, 17, 1, 39, 18, 1, 39, 19, 1, 39,
            38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1, 39, 44, 1, 39,
            45, 1, 39, 0, 1, 120, 3, 1, 120, 7, 1, 120, 8, 1, 120, 11, 1, 120, 12, 1,
            120, 13, 1, 120, 14, 1, 120, 17, 1, 120, 18, 1, 120, 19, 1, 120, 0, 1, 30, 3,
            1, 30, 4, 1, 30, 7, 1, 30, 8, 1, 30, 9, 1, 30, 11, 1, 30, 12, 1, 30, 13, 1,
            30, 14, 1, 30, 16, 1, 30, 17, 1, 30, 18, 1, 30, 19, 1, 30, 38, 1, 30, 39, 1,
            30, 40, 1, 30, 42, 1, 30, 43, 1, 30, 44, 1, 30, 45, 1, 30, 0, 1, 31, 3, 1,
            31, 4, 1, 31, 7, 1, 31, 8, 1, 31, 9, 1, 31, 11, 1, 31, 12, 1, 31, 13, 1, 31,
            14, 1, 31, 16, 1, 31, 17, 1, 31, 18, 1, 31, 19, 1, 31, 38, 1, 31, 39, 1, 31,
            40, 1, 31, 41, 1, 31, 42, 1, 31, 43, 1, 31, 44, 1, 31, 45, 1, 31, 0, 1, 32,
            3, 1, 32, 4, 1, 32, 7, 1, 32, 8, 1, 32, 9, 1, 32, 11, 1, 32, 12, 1, 32, 13,
            1, 32, 14, 1, 32, 16, 1, 32, 17, 1, 32, 18, 1, 32, 19, 1, 32, 38, 1, 32, 39,
            1, 32, 40, 1, 32, 42, 1, 32, 43, 1, 32, 44, 1, 32, 45, 1, 32, 0, 1, 33, 3, 1,
            33, 4, 1, 33, 7, 1, 33, 8, 1, 33, 9, 1, 33, 11, 1, 33, 12, 1, 33, 13, 1, 33,
            14, 1, 33, 16, 1, 33, 17, 1, 33, 18, 1, 33, 19, 1, 33, 38, 1, 33, 39, 1, 33,
            40, 1, 33, 41, 1, 33, 42, 1, 33, 43, 1, 33, 44, 1, 33, 45, 1, 33, 0, 1, 34,
            3, 1, 34, 4, 1, 34, 7, 1, 34, 8, 1, 34, 9, 1, 34, 11, 1, 34, 12, 1, 34, 13,
            1, 34, 14, 1, 34, 16, 1, 34, 17, 1, 34, 18, 1, 34, 19, 1, 34, 38, 1, 34, 39,
            1, 34, 40, 1, 34, 42, 1, 34, 43, 1, 34, 44, 1, 34, 45, 1, 34, 0, 1, 35, 3, 1,
            35, 4, 1, 35, 7, 1, 35, 8, 1, 35, 9, 1, 35, 11, 1, 35, 12, 1, 35, 13, 1, 35,
            14, 1, 35, 16, 1, 35, 17, 1, 35, 18, 1, 35, 19, 1, 35, 38, 1, 35, 39, 1, 35,
            40, 1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35, 45, 1, 35, 0, 1, 36,
            3, 1, 36, 4, 1, 36, 7, 1, 36, 8, 1, 36, 9, 1, 36, 11, 1, 36, 12, 1, 36, 13,
            1, 36, 14, 1, 36, 16, 1, 36, 17, 1, 36, 18, 1, 36, 19, 1, 36, 38, 1, 36, 39,
            1, 36, 40, 1, 36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 45, 1, 36, 0,
            1, 28, 3, 1, 28, 4, 1, 28, 7, 1, 28, 8, 1, 28, 9, 1, 28, 11, 1, 28, 12, 1,
            28, 13, 1, 28, 14, 1, 28, 16, 1, 28, 17, 1, 28, 18, 1, 28, 19, 1, 28, 38, 1,
            28, 39, 1, 28, 40, 1, 28, 42, 1, 28, 43, 1, 28, 44, 1, 28, 45, 1, 28, 0, 1,
            29, 3, 1, 29, 4, 1, 29, 7, 1, 29, 8, 1, 29, 9, 1, 29, 11, 1, 29, 12, 1, 29,
            13, 1, 29, 14, 1, 29, 16, 1, 29, 17, 1, 29, 18, 1, 29, 19, 1, 29, 38, 1, 29,
            39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29, 43, 1, 29, 44, 1, 29, 45, 1, 29,
            0, 1, 44, 3, 1, 44, 4, 1, 44, 7, 1, 44, 8, 1, 44, 9, 1, 44, 11, 1, 44, 12, 1,
            44, 13, 1, 44, 14, 1, 44, 16, 1, 44, 17, 1, 44, 18, 1, 44, 19, 1, 44, 38, 1,
            44, 44, 1, 44, 45, 1, 44, 3, 1, 122, 18, 1, 122, 0, 1, 121, 3, 1, 121, 7, 1,
            121, 8, 1, 121, 11, 1, 121, 12, 1, 121, 13, 1, 121, 14, 1, 121, 17, 1, 121,
            18, 1, 121, 19, 1, 121, 3, 1, 124, 18, 1, 124, 18, 1, 126, 3, 1, 123, 18, 1,
            123, 3, 1, 125, 18, 1, 125, 0, 1, 38, 3, 1, 38, 4, 1, 38, 7, 1, 38, 8, 1, 38,
            9, 1, 38, 11, 1, 38, 12, 1, 38, 13, 1, 38, 14, 1, 38, 16, 1, 38, 17, 1, 38,
            18, 1, 38, 19, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38,
            43, 1, 38, 44, 1, 38, 45, 1, 38, 18, 1, 128, 18, 1, 127, 18, 1, 47, 9, 1,
            130, 18, 1, 130, 9, 1, 129, 18, 1, 129, 9, 1, 53, 18, 1, 53, 9, 1, 130, 18,
            1, 130, 9, 1, 54, 18, 1, 54, 18, 1, 51, 18, 1, 48, 18, 1, 49, 18, 1, 52, 18,
            1, 50, 0, 1, 45, 3, 1, 45, 4, 1, 45, 7, 1, 45, 8, 1, 45, 9, 1, 45, 11, 1, 45,
            12, 1, 45, 13, 1, 45, 14, 1, 45, 16, 1, 45, 17, 1, 45, 18, 1, 45, 19, 1, 45,
            38, 1, 45, 39, 1, 45, 40, 1, 45, 41, 1, 45, 42, 1, 45, 43, 1, 45, 44, 1, 45,
            45, 1, 45, 18, 1, 46, 0, 1, 14, 3, 1, 14, 4, 1, 14, 7, 1, 14, 8, 1, 14, 11,
            1, 14, 12, 1, 14, 13, 1, 14, 14, 1, 14, 16, 1, 14, 17, 1, 14, 19, 1, 14, 38,
            1, 14, 45, 1, 14, 0, 1, 13, 3, 1, 13, 4, 1, 13, 7, 1, 13, 8, 1, 13, 11, 1,
            13, 12, 1, 13, 13, 1, 13, 14, 1, 13, 16, 1, 13, 17, 1, 13, 19, 1, 13, 38, 1,
            13, 45, 1, 13, 3, 1, 109, 4, 1, 109, 16, 1, 109, 38, 1, 109, 45, 1, 109, 3,
            1, 4, 38, 1, 4, 45, 1, 4, 0, 1, 106, 3, 1, 106, 4, 1, 106, 7, 1, 106, 8, 1,
            106, 11, 1, 106, 12, 1, 106, 13, 1, 106, 14, 1, 106, 16, 1, 106, 17, 1, 106,
            19, 1, 106, 38, 1, 106, 45, 1, 106, 0, 1, 12, 3, 1, 12, 4, 1, 12, 7, 1, 12,
            8, 1, 12, 11, 1, 12, 12, 1, 12, 13, 1, 12, 14, 1, 12, 16, 1, 12, 17, 1, 12,
            19, 1, 12, 38, 1, 12, 45, 1, 12, 3, 1, 108, 4, 1, 108, 16, 1, 108, 38, 1,
            108, 45, 1, 108, 0, 1, 107, 3, 1, 107, 4, 1, 107, 7, 1, 107, 8, 1, 107, 11,
            1, 107, 12, 1, 107, 13, 1, 107, 14, 1, 107, 16, 1, 107, 17, 1, 107, 19, 1,
            107, 38, 1, 107, 45, 1, 107, 3, 1, 113, 16, 1, 113, 38, 1, 113, 45, 1, 113,
            0, 1, 58, 3, 1, 58, 4, 1, 58, 11, 1, 58, 13, 1, 58, 16, 1, 58, 38, 1, 58, 45,
            1, 58, 0, 1, 59, 3, 1, 59, 4, 1, 59, 11, 1, 59, 13, 1, 59, 16, 1, 59, 38, 1,
            59, 45, 1, 59, 0, 1, 60, 3, 1, 60, 4, 1, 60, 11, 1, 60, 13, 1, 60, 16, 1, 60,
            38, 1, 60, 45, 1, 60, 3, 1, 8, 4, 1, 8, 16, 1, 8, 38, 1, 8, 45, 1, 8, 3, 1,
            7, 4, 1, 7, 16, 1, 7, 38, 1, 7, 45, 1, 7, 3, 1, 9, 4, 1, 9, 16, 1, 9, 38, 1,
            9, 45, 1, 9, 3, 1, 10, 4, 1, 10, 16, 1, 10, 38, 1, 10, 45, 1, 10, 3, 1, 11,
            4, 1, 11, 16, 1, 11, 38, 1, 11, 45, 1, 11, 3, 1, 110, 4, 1, 110, 16, 1, 110,
            38, 1, 110, 45, 1, 110, 3, 1, 112, 16, 1, 112, 38, 1, 112, 45, 1, 112, 3, 1,
            111, 4, 1, 111, 16, 1, 111, 38, 1, 111, 45, 1, 111, 3, 1, 57, 38, 1, 57, 3,
            1, 55, 38, 1, 55, 45, 1, 55, 3, 1, 56, 38, 1, 56, 45, 1, 56, 3, 1, 6, 38, 1,
            6, 45, 1, 6, 0, 1, 0, 4, 1, 0, 46, 1, 0, 0, 1, 1, 4, 1, 1, 46, 1, 1, 3, 1, 5,
            38, 1, 5, 45, 1, 5, 0, 1, 101, 4, 1, 101, 46, 1, 101, 0, 1, 80, 4, 1, 80, 46,
            1, 80, 0, 1, 178, 11, 1, 178, 13, 1, 178, 38, 1, 178, 38, 1, 180, 0, 1, 179,
            11, 1, 179, 13, 1, 179, 38, 1, 179, 0, 1, 79, 4, 1, 79, 46, 1, 79, 0, 1, 82,
            4, 1, 82, 46, 1, 82, 0, 1, 81, 4, 1, 81, 46, 1, 81, 0, 1, 69, 4, 1, 69, 46,
            1, 69, 0, 1, 175, 1, 1, 175, 2, 1, 175, 3, 1, 175, 4, 1, 175, 5, 1, 175, 6,
            1, 175, 7, 1, 175, 8, 1, 175, 9, 1, 175, 10, 1, 175, 11, 1, 175, 12, 1, 175,
            13, 1, 175, 14, 1, 175, 15, 1, 175, 16, 1, 175, 17, 1, 175, 18, 1, 175, 19,
            1, 175, 20, 1, 175, 21, 1, 175, 22, 1, 175, 23, 1, 175, 24, 1, 175, 25, 1,
            175, 26, 1, 175, 27, 1, 175, 28, 1, 175, 29, 1, 175, 30, 1, 175, 31, 1, 175,
            32, 1, 175, 33, 1, 175, 34, 1, 175, 35, 1, 175, 36, 1, 175, 37, 1, 175, 38,
            1, 175, 39, 1, 175, 40, 1, 175, 41, 1, 175, 42, 1, 175, 43, 1, 175, 44, 1,
            175, 38, 1, 177, 0, 1, 176, 1, 1, 176, 2, 1, 176, 3, 1, 176, 4, 1, 176, 5, 1,
            176, 6, 1, 176, 7, 1, 176, 8, 1, 176, 9, 1, 176, 10, 1, 176, 11, 1, 176, 12,
            1, 176, 13, 1, 176, 14, 1, 176, 15, 1, 176, 16, 1, 176, 17, 1, 176, 18, 1,
            176, 19, 1, 176, 20, 1, 176, 21, 1, 176, 22, 1, 176, 23, 1, 176, 24, 1, 176,
            25, 1, 176, 26, 1, 176, 27, 1, 176, 28, 1, 176, 29, 1, 176, 30, 1, 176, 31,
            1, 176, 32, 1, 176, 33, 1, 176, 34, 1, 176, 35, 1, 176, 36, 1, 176, 37, 1,
            176, 38, 1, 176, 39, 1, 176, 40, 1, 176, 41, 1, 176, 42, 1, 176, 43, 1, 176,
            44, 1, 176, 0, 1, 68, 4, 1, 68, 46, 1, 68, 0, 1, 70, 4, 1, 70, 46, 1, 70, 38,
            1, 57, 0, 1, 71, 4, 1, 71, 46, 1, 71, 0, 1, 72, 4, 1, 72, 46, 1, 72, 0, 1,
            73, 4, 1, 73, 46, 1, 73, 0, 1, 74, 4, 1, 74, 46, 1, 74, 0, 1, 76, 4, 1, 76,
            46, 1, 76, 0, 1, 75, 4, 1, 75, 46, 1, 75, 0, 1, 78, 4, 1, 78, 46, 1, 78, 0,
            1, 77, 4, 1, 77, 46, 1, 77, 0, 1, 86, 4, 1, 86, 46, 1, 86, 0, 1, 85, 4, 1,
            85, 46, 1, 85, 0, 1, 88, 4, 1, 88, 46, 1, 88, 0, 1, 87, 4, 1, 87, 46, 1, 87,
            0, 1, 89, 4, 1, 89, 46, 1, 89, 0, 1, 90, 4, 1, 90, 46, 1, 90, 0, 1, 84, 4, 1,
            84, 46, 1, 84, 0, 1, 83, 4, 1, 83, 46, 1, 83, 0, 1, 91, 4, 1, 91, 46, 1, 91,
            0, 1, 92, 4, 1, 92, 46, 1, 92, 0, 1, 94, 4, 1, 94, 46, 1, 94, 0, 1, 93, 4, 1,
            93, 46, 1, 93, 18, 1, 61, 18, 1, 62, 18, 1, 63, 18, 1, 66, 18, 1, 64, 18, 1,
            65, 0, 1, 99, 4, 1, 99, 46, 1, 99, 18, 1, 67, 0, 1, 98, 4, 1, 98, 46, 1, 98,
            0, 1, 97, 4, 1, 97, 46, 1, 97, 0, 1, 100, 4, 1, 100, 46, 1, 100, 0, 1, 95, 4,
            1, 95, 46, 1, 95, 0, 1, 96, 4, 1, 96, 46, 1, 96, 0, 1, 102, 4, 1, 102, 46, 1,
            102, 0, 1, 103, 4, 1, 103, 46, 1, 103, 46, 1, 181, 46, 1, 182,
        ],
        reduce_offsets: &[
            0, 0, 0, 3, 6, 6, 21, 81, 81, 147, 213, 213, 213, 279, 345, 411, 477, 483,
            498, 513, 516, 528, 528, 540, 552, 564, 564, 576, 588, 600, 600, 612, 624,
            624, 690, 702, 705, 717, 717, 783, 849, 849, 849, 849, 915, 948, 1011, 1077,
            1140, 1206, 1269, 1335, 1401, 1464, 1530, 1530, 1581, 1587, 1620, 1626, 1629,
            1635, 1641, 1641, 1707, 1710, 1713, 1716, 1722, 1728, 1734, 1740, 1746, 1749,
            1752, 1752, 1755, 1758, 1761, 1761, 1827, 1830, 1872, 1914, 1914, 1929, 1938,
            1980, 2022, 2037, 2079, 2091, 2091, 2091, 2115, 2139, 2163, 2178, 2193, 2193,
            2208, 2223, 2238, 2253, 2265, 2280, 2286, 2295, 2304, 2313, 2322, 2322, 2331,
            2340, 2340, 2340, 2349, 2349, 2349, 2358, 2370, 2373, 2385, 2385, 2394, 2394,
            2394, 2403, 2403, 2412, 2412, 2412, 2421, 2556, 2559, 2694, 2694, 2703, 2703,
            2712, 2712, 2715, 2715, 2724, 2724, 2733, 2733, 2733, 2742, 2742, 2751, 2751,
            2760, 2760, 2769, 2769, 2778, 2778, 2787, 2787, 2796, 2796, 2805, 2805, 2814,
            2814, 2823, 2823, 2832, 2832, 2841, 2841, 2841, 2850, 2850, 2859, 2859, 2859,
            2868, 2868, 2877, 2877, 2886, 2886, 2895, 2895, 2895, 2895, 2898, 2901, 2904,
            2904, 2907, 2910, 2910, 2913, 2913, 2922, 2925, 2925, 2934, 2943, 2943, 2952,
            2952, 2952, 2961, 2961, 2970, 2970, 2979, 2988, 2991, 2994, 2994, 2994,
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
    const HAS_TERMINAL_FOLDS: bool = false;
    const DIRECT: Option<::rusty_lr_core::parser::table::DirectTables> = {
        static ACTIONS: [u32; 10320usize] = Parser::__ROWS
            .actions::<10320usize>(48usize);
        static GOTOS: [u16; 7955usize] = Parser::__ROWS.gotos::<7955usize>(37usize);
        Some(::rusty_lr_core::parser::table::DirectTables {
            width: 48usize,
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
            }; 184usize];
            let mut i = 0;
            while i < 184usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 215usize];
            states[214usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[10, 11, 2, 195, 196, 2, 198, 199, 2];
            const STEPS: &[u16] = &[32768, 17, 18, 38, 18, 38];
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
                                let mut values = [const { None }; 6569usize];
                                values[0] = Some(
                                    TermAction::Shift(ShiftTarget::new(1, true)),
                                );
                                values[1] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, true)),
                                );
                                values[5] = Some(
                                    TermAction::Shift(ShiftTarget::new(113, false)),
                                );
                                values[6] = Some(TermAction::Reduce(3));
                                values[19] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, true)),
                                );
                                values[20] = Some(TermAction::Reduce(2));
                                values[21] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, false)),
                                );
                                values[22] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, true)),
                                );
                                values[25] = Some(TermAction::Reduce(109));
                                values[26] = Some(TermAction::Reduce(109));
                                values[29] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[30] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[33] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[34] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[35] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[36] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[38] = Some(TermAction::Reduce(109));
                                values[39] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[41] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[60] = Some(TermAction::Reduce(109));
                                values[67] = Some(TermAction::Reduce(109));
                                values[68] = Some(TermAction::Reduce(27));
                                values[71] = Some(TermAction::Reduce(27));
                                values[72] = Some(TermAction::Reduce(27));
                                values[73] = Some(
                                    TermAction::Shift(ShiftTarget::new(7, false)),
                                );
                                values[75] = Some(TermAction::Reduce(27));
                                values[76] = Some(TermAction::Reduce(27));
                                values[79] = Some(TermAction::Reduce(27));
                                values[80] = Some(TermAction::Reduce(27));
                                values[81] = Some(TermAction::Reduce(27));
                                values[82] = Some(TermAction::Reduce(27));
                                values[84] = Some(TermAction::Reduce(27));
                                values[85] = Some(TermAction::Reduce(27));
                                values[87] = Some(TermAction::Reduce(27));
                                values[106] = Some(TermAction::Reduce(27));
                                values[107] = Some(TermAction::Reduce(27));
                                values[108] = Some(TermAction::Reduce(27));
                                values[109] = Some(TermAction::Reduce(27));
                                values[110] = Some(TermAction::Reduce(27));
                                values[111] = Some(TermAction::Reduce(27));
                                values[112] = Some(TermAction::Reduce(27));
                                values[113] = Some(TermAction::Reduce(27));
                                values[114] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[121] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[122] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[125] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[126] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[127] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[128] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[131] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[133] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[159] = Some(
                                    TermAction::Shift(ShiftTarget::new(81, true)),
                                );
                                values[160] = Some(TermAction::Reduce(27));
                                values[163] = Some(TermAction::Reduce(27));
                                values[164] = Some(TermAction::Reduce(27));
                                values[167] = Some(TermAction::Reduce(27));
                                values[168] = Some(TermAction::Reduce(27));
                                values[169] = Some(TermAction::Reduce(27));
                                values[171] = Some(TermAction::Reduce(27));
                                values[172] = Some(TermAction::Reduce(27));
                                values[173] = Some(TermAction::Reduce(27));
                                values[174] = Some(TermAction::Reduce(27));
                                values[176] = Some(TermAction::Reduce(27));
                                values[177] = Some(TermAction::Reduce(27));
                                values[178] = Some(TermAction::Reduce(27));
                                values[179] = Some(TermAction::Reduce(27));
                                values[198] = Some(TermAction::Reduce(27));
                                values[199] = Some(TermAction::Reduce(27));
                                values[200] = Some(TermAction::Reduce(27));
                                values[201] = Some(TermAction::Reduce(27));
                                values[202] = Some(TermAction::Reduce(27));
                                values[203] = Some(TermAction::Reduce(27));
                                values[204] = Some(TermAction::Reduce(27));
                                values[205] = Some(TermAction::Reduce(27));
                                values[206] = Some(TermAction::Reduce(26));
                                values[209] = Some(TermAction::Reduce(26));
                                values[210] = Some(TermAction::Reduce(26));
                                values[213] = Some(TermAction::Reduce(26));
                                values[214] = Some(TermAction::Reduce(26));
                                values[215] = Some(TermAction::Reduce(26));
                                values[217] = Some(TermAction::Reduce(26));
                                values[218] = Some(TermAction::Reduce(26));
                                values[219] = Some(TermAction::Reduce(26));
                                values[220] = Some(TermAction::Reduce(26));
                                values[222] = Some(TermAction::Reduce(26));
                                values[223] = Some(TermAction::Reduce(26));
                                values[224] = Some(TermAction::Reduce(26));
                                values[225] = Some(TermAction::Reduce(26));
                                values[244] = Some(TermAction::Reduce(26));
                                values[245] = Some(TermAction::Reduce(26));
                                values[246] = Some(TermAction::Reduce(26));
                                values[247] = Some(TermAction::Reduce(26));
                                values[248] = Some(TermAction::Reduce(26));
                                values[249] = Some(TermAction::Reduce(26));
                                values[250] = Some(TermAction::Reduce(26));
                                values[251] = Some(TermAction::Reduce(26));
                                values[252] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[259] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[260] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[263] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[264] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[265] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[266] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[269] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[271] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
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
                                values[310] = Some(TermAction::Reduce(40));
                                values[311] = Some(TermAction::Reduce(40));
                                values[312] = Some(TermAction::Reduce(40));
                                values[313] = Some(TermAction::Reduce(40));
                                values[314] = Some(TermAction::Reduce(40));
                                values[315] = Some(TermAction::Reduce(40));
                                values[316] = Some(TermAction::Reduce(40));
                                values[317] = Some(TermAction::Reduce(40));
                                values[318] = Some(TermAction::Reduce(41));
                                values[321] = Some(TermAction::Reduce(41));
                                values[322] = Some(TermAction::Reduce(41));
                                values[325] = Some(TermAction::Reduce(41));
                                values[326] = Some(TermAction::Reduce(41));
                                values[327] = Some(TermAction::Reduce(41));
                                values[329] = Some(TermAction::Reduce(41));
                                values[330] = Some(TermAction::Reduce(41));
                                values[331] = Some(TermAction::Reduce(41));
                                values[332] = Some(TermAction::Reduce(41));
                                values[334] = Some(TermAction::Reduce(41));
                                values[335] = Some(TermAction::Reduce(41));
                                values[336] = Some(TermAction::Reduce(41));
                                values[337] = Some(TermAction::Reduce(41));
                                values[356] = Some(TermAction::Reduce(41));
                                values[357] = Some(TermAction::Reduce(41));
                                values[358] = Some(TermAction::Reduce(41));
                                values[359] = Some(TermAction::Reduce(41));
                                values[360] = Some(TermAction::Reduce(41));
                                values[361] = Some(TermAction::Reduce(41));
                                values[362] = Some(TermAction::Reduce(41));
                                values[363] = Some(TermAction::Reduce(41));
                                values[364] = Some(TermAction::Reduce(42));
                                values[367] = Some(TermAction::Reduce(42));
                                values[368] = Some(TermAction::Reduce(42));
                                values[371] = Some(TermAction::Reduce(42));
                                values[372] = Some(TermAction::Reduce(42));
                                values[373] = Some(TermAction::Reduce(42));
                                values[375] = Some(TermAction::Reduce(42));
                                values[376] = Some(TermAction::Reduce(42));
                                values[377] = Some(TermAction::Reduce(42));
                                values[378] = Some(TermAction::Reduce(42));
                                values[380] = Some(TermAction::Reduce(42));
                                values[381] = Some(TermAction::Reduce(42));
                                values[382] = Some(TermAction::Reduce(42));
                                values[383] = Some(TermAction::Reduce(42));
                                values[402] = Some(TermAction::Reduce(42));
                                values[403] = Some(TermAction::Reduce(42));
                                values[404] = Some(TermAction::Reduce(42));
                                values[405] = Some(TermAction::Reduce(42));
                                values[406] = Some(TermAction::Reduce(42));
                                values[407] = Some(TermAction::Reduce(42));
                                values[408] = Some(TermAction::Reduce(42));
                                values[409] = Some(TermAction::Reduce(42));
                                values[410] = Some(TermAction::Reduce(43));
                                values[413] = Some(TermAction::Reduce(43));
                                values[414] = Some(TermAction::Reduce(43));
                                values[417] = Some(TermAction::Reduce(43));
                                values[418] = Some(TermAction::Reduce(43));
                                values[419] = Some(TermAction::Reduce(43));
                                values[421] = Some(TermAction::Reduce(43));
                                values[422] = Some(TermAction::Reduce(43));
                                values[423] = Some(TermAction::Reduce(43));
                                values[424] = Some(TermAction::Reduce(43));
                                values[426] = Some(TermAction::Reduce(43));
                                values[427] = Some(TermAction::Reduce(43));
                                values[428] = Some(TermAction::Reduce(43));
                                values[429] = Some(TermAction::Reduce(43));
                                values[448] = Some(TermAction::Reduce(43));
                                values[449] = Some(TermAction::Reduce(43));
                                values[450] = Some(TermAction::Reduce(43));
                                values[451] = Some(TermAction::Reduce(43));
                                values[452] = Some(TermAction::Reduce(43));
                                values[453] = Some(TermAction::Reduce(43));
                                values[454] = Some(TermAction::Reduce(43));
                                values[455] = Some(TermAction::Reduce(43));
                                values[456] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[459] = Some(TermAction::Reduce(123));
                                values[463] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[464] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[467] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[468] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[469] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[470] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[473] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[474] = Some(TermAction::Reduce(123));
                                values[475] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[501] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, true)),
                                );
                                values[502] = Some(TermAction::Reduce(115));
                                values[508] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, true)),
                                );
                                values[513] = Some(TermAction::Reduce(115));
                                values[515] = Some(TermAction::Reduce(115));
                                values[522] = Some(TermAction::Reduce(115));
                                values[547] = Some(TermAction::Reduce(115));
                                values[548] = Some(TermAction::Reduce(114));
                                values[559] = Some(TermAction::Reduce(114));
                                values[561] = Some(TermAction::Reduce(114));
                                values[568] = Some(TermAction::Reduce(114));
                                values[593] = Some(TermAction::Reduce(114));
                                values[594] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, true)),
                                );
                                values[605] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, true)),
                                );
                                values[607] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, true)),
                                );
                                values[614] = Some(TermAction::Reduce(119));
                                values[639] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, true)),
                                );
                                values[640] = Some(TermAction::Reduce(15));
                                values[651] = Some(TermAction::Reduce(15));
                                values[653] = Some(TermAction::Reduce(15));
                                values[660] = Some(TermAction::Reduce(15));
                                values[684] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[685] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, true)),
                                );
                                values[730] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, true)),
                                );
                                values[731] = Some(TermAction::Reduce(16));
                                values[742] = Some(TermAction::Reduce(16));
                                values[744] = Some(TermAction::Reduce(16));
                                values[751] = Some(TermAction::Reduce(16));
                                values[752] = Some(TermAction::Reduce(17));
                                values[763] = Some(TermAction::Reduce(17));
                                values[765] = Some(TermAction::Reduce(17));
                                values[772] = Some(TermAction::Reduce(17));
                                values[773] = Some(TermAction::Reduce(21));
                                values[784] = Some(TermAction::Reduce(21));
                                values[786] = Some(TermAction::Reduce(21));
                                values[793] = Some(TermAction::Reduce(21));
                                values[817] = Some(
                                    TermAction::Shift(ShiftTarget::new(25, false)),
                                );
                                values[818] = Some(
                                    TermAction::Shift(ShiftTarget::new(26, true)),
                                );
                                values[852] = Some(
                                    TermAction::Shift(ShiftTarget::new(27, true)),
                                );
                                values[853] = Some(TermAction::Reduce(22));
                                values[864] = Some(TermAction::Reduce(22));
                                values[866] = Some(TermAction::Reduce(22));
                                values[873] = Some(TermAction::Reduce(22));
                                values[874] = Some(TermAction::Reduce(23));
                                values[885] = Some(TermAction::Reduce(23));
                                values[887] = Some(TermAction::Reduce(23));
                                values[894] = Some(TermAction::Reduce(23));
                                values[895] = Some(TermAction::Reduce(18));
                                values[906] = Some(TermAction::Reduce(18));
                                values[908] = Some(TermAction::Reduce(18));
                                values[915] = Some(TermAction::Reduce(18));
                                values[939] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, false)),
                                );
                                values[940] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, true)),
                                );
                                values[972] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, true)),
                                );
                                values[973] = Some(TermAction::Reduce(19));
                                values[984] = Some(TermAction::Reduce(19));
                                values[986] = Some(TermAction::Reduce(19));
                                values[993] = Some(TermAction::Reduce(19));
                                values[994] = Some(TermAction::Reduce(20));
                                values[1005] = Some(TermAction::Reduce(20));
                                values[1007] = Some(TermAction::Reduce(20));
                                values[1014] = Some(TermAction::Reduce(20));
                                values[1015] = Some(
                                    TermAction::Shift(ShiftTarget::new(33, false)),
                                );
                                values[1016] = Some(TermAction::Reduce(25));
                                values[1019] = Some(TermAction::Reduce(25));
                                values[1020] = Some(TermAction::Reduce(25));
                                values[1023] = Some(TermAction::Reduce(25));
                                values[1024] = Some(TermAction::Reduce(25));
                                values[1025] = Some(TermAction::Reduce(25));
                                values[1027] = Some(TermAction::Reduce(25));
                                values[1028] = Some(TermAction::Reduce(25));
                                values[1029] = Some(TermAction::Reduce(25));
                                values[1030] = Some(TermAction::Reduce(25));
                                values[1032] = Some(TermAction::Reduce(25));
                                values[1033] = Some(TermAction::Reduce(25));
                                values[1034] = Some(TermAction::Reduce(25));
                                values[1035] = Some(TermAction::Reduce(25));
                                values[1054] = Some(TermAction::Reduce(25));
                                values[1055] = Some(TermAction::Reduce(25));
                                values[1056] = Some(TermAction::Reduce(25));
                                values[1057] = Some(TermAction::Reduce(25));
                                values[1058] = Some(TermAction::Reduce(25));
                                values[1059] = Some(TermAction::Reduce(25));
                                values[1060] = Some(TermAction::Reduce(25));
                                values[1061] = Some(TermAction::Reduce(25));
                                values[1062] = Some(TermAction::Reduce(116));
                                values[1073] = Some(TermAction::Reduce(116));
                                values[1075] = Some(TermAction::Reduce(116));
                                values[1082] = Some(TermAction::Reduce(116));
                                values[1083] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, true)),
                                );
                                values[1094] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, true)),
                                );
                                values[1096] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, true)),
                                );
                                values[1103] = Some(TermAction::Reduce(118));
                                values[1104] = Some(TermAction::Reduce(117));
                                values[1115] = Some(TermAction::Reduce(117));
                                values[1117] = Some(TermAction::Reduce(117));
                                values[1124] = Some(TermAction::Reduce(117));
                                values[1125] = Some(
                                    TermAction::Shift(ShiftTarget::new(38, false)),
                                );
                                values[1126] = Some(TermAction::Reduce(24));
                                values[1129] = Some(TermAction::Reduce(24));
                                values[1130] = Some(TermAction::Reduce(24));
                                values[1133] = Some(TermAction::Reduce(24));
                                values[1134] = Some(TermAction::Reduce(24));
                                values[1135] = Some(TermAction::Reduce(24));
                                values[1137] = Some(TermAction::Reduce(24));
                                values[1138] = Some(TermAction::Reduce(24));
                                values[1139] = Some(TermAction::Reduce(24));
                                values[1140] = Some(TermAction::Reduce(24));
                                values[1142] = Some(TermAction::Reduce(24));
                                values[1143] = Some(TermAction::Reduce(24));
                                values[1144] = Some(TermAction::Reduce(24));
                                values[1145] = Some(TermAction::Reduce(24));
                                values[1164] = Some(TermAction::Reduce(24));
                                values[1165] = Some(TermAction::Reduce(24));
                                values[1166] = Some(TermAction::Reduce(24));
                                values[1167] = Some(TermAction::Reduce(24));
                                values[1168] = Some(TermAction::Reduce(24));
                                values[1169] = Some(TermAction::Reduce(24));
                                values[1170] = Some(TermAction::Reduce(24));
                                values[1171] = Some(TermAction::Reduce(24));
                                values[1172] = Some(TermAction::Reduce(37));
                                values[1175] = Some(TermAction::Reduce(37));
                                values[1176] = Some(TermAction::Reduce(37));
                                values[1179] = Some(TermAction::Reduce(37));
                                values[1180] = Some(TermAction::Reduce(37));
                                values[1181] = Some(TermAction::Reduce(37));
                                values[1183] = Some(TermAction::Reduce(37));
                                values[1184] = Some(TermAction::Reduce(37));
                                values[1185] = Some(TermAction::Reduce(37));
                                values[1186] = Some(TermAction::Reduce(37));
                                values[1188] = Some(TermAction::Reduce(37));
                                values[1189] = Some(TermAction::Reduce(37));
                                values[1190] = Some(TermAction::Reduce(37));
                                values[1191] = Some(TermAction::Reduce(37));
                                values[1210] = Some(TermAction::Reduce(37));
                                values[1211] = Some(TermAction::Reduce(37));
                                values[1212] = Some(TermAction::Reduce(37));
                                values[1213] = Some(TermAction::Reduce(37));
                                values[1214] = Some(TermAction::Reduce(37));
                                values[1215] = Some(TermAction::Reduce(37));
                                values[1216] = Some(TermAction::Reduce(37));
                                values[1217] = Some(TermAction::Reduce(37));
                                values[1218] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[1248] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[1249] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1250] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1251] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1252] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, true)),
                                );
                                values[1253] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1254] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[1261] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[1262] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1265] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[1266] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1267] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1268] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1271] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[1273] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1274] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
                                values[1275] = Some(TermAction::Reduce(39));
                                values[1278] = Some(TermAction::Reduce(39));
                                values[1279] = Some(TermAction::Reduce(39));
                                values[1282] = Some(TermAction::Reduce(39));
                                values[1283] = Some(TermAction::Reduce(39));
                                values[1284] = Some(TermAction::Reduce(39));
                                values[1286] = Some(TermAction::Reduce(39));
                                values[1287] = Some(TermAction::Reduce(39));
                                values[1288] = Some(TermAction::Reduce(39));
                                values[1289] = Some(TermAction::Reduce(39));
                                values[1291] = Some(TermAction::Reduce(39));
                                values[1292] = Some(TermAction::Reduce(39));
                                values[1293] = Some(TermAction::Reduce(39));
                                values[1294] = Some(TermAction::Reduce(39));
                                values[1313] = Some(TermAction::Reduce(39));
                                values[1314] = Some(TermAction::Reduce(39));
                                values[1315] = Some(TermAction::Reduce(39));
                                values[1316] = Some(TermAction::Reduce(39));
                                values[1317] = Some(TermAction::Reduce(39));
                                values[1318] = Some(TermAction::Reduce(39));
                                values[1319] = Some(TermAction::Reduce(39));
                                values[1320] = Some(TermAction::Reduce(39));
                                values[1321] = Some(TermAction::Reduce(120));
                                values[1324] = Some(TermAction::Reduce(120));
                                values[1328] = Some(TermAction::Reduce(120));
                                values[1329] = Some(TermAction::Reduce(120));
                                values[1332] = Some(TermAction::Reduce(120));
                                values[1333] = Some(TermAction::Reduce(120));
                                values[1334] = Some(TermAction::Reduce(120));
                                values[1335] = Some(TermAction::Reduce(120));
                                values[1338] = Some(TermAction::Reduce(120));
                                values[1339] = Some(TermAction::Reduce(120));
                                values[1340] = Some(TermAction::Reduce(120));
                                values[1360] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[1361] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1362] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1363] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1364] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, true)),
                                );
                                values[1365] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1366] = Some(TermAction::Reduce(30));
                                values[1369] = Some(TermAction::Reduce(30));
                                values[1370] = Some(TermAction::Reduce(30));
                                values[1373] = Some(TermAction::Reduce(30));
                                values[1374] = Some(TermAction::Reduce(30));
                                values[1375] = Some(TermAction::Reduce(30));
                                values[1377] = Some(TermAction::Reduce(30));
                                values[1378] = Some(TermAction::Reduce(30));
                                values[1379] = Some(TermAction::Reduce(30));
                                values[1380] = Some(TermAction::Reduce(30));
                                values[1382] = Some(TermAction::Reduce(30));
                                values[1383] = Some(TermAction::Reduce(30));
                                values[1384] = Some(TermAction::Reduce(30));
                                values[1385] = Some(TermAction::Reduce(30));
                                values[1404] = Some(TermAction::Reduce(30));
                                values[1405] = Some(TermAction::Reduce(30));
                                values[1406] = Some(TermAction::Reduce(30));
                                values[1407] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1408] = Some(TermAction::Reduce(30));
                                values[1409] = Some(TermAction::Reduce(30));
                                values[1410] = Some(TermAction::Reduce(30));
                                values[1411] = Some(TermAction::Reduce(30));
                                values[1412] = Some(TermAction::Reduce(31));
                                values[1415] = Some(TermAction::Reduce(31));
                                values[1416] = Some(TermAction::Reduce(31));
                                values[1419] = Some(TermAction::Reduce(31));
                                values[1420] = Some(TermAction::Reduce(31));
                                values[1421] = Some(TermAction::Reduce(31));
                                values[1423] = Some(TermAction::Reduce(31));
                                values[1424] = Some(TermAction::Reduce(31));
                                values[1425] = Some(TermAction::Reduce(31));
                                values[1426] = Some(TermAction::Reduce(31));
                                values[1428] = Some(TermAction::Reduce(31));
                                values[1429] = Some(TermAction::Reduce(31));
                                values[1430] = Some(TermAction::Reduce(31));
                                values[1431] = Some(TermAction::Reduce(31));
                                values[1450] = Some(TermAction::Reduce(31));
                                values[1451] = Some(TermAction::Reduce(31));
                                values[1452] = Some(TermAction::Reduce(31));
                                values[1453] = Some(TermAction::Reduce(31));
                                values[1454] = Some(TermAction::Reduce(31));
                                values[1455] = Some(TermAction::Reduce(31));
                                values[1456] = Some(TermAction::Reduce(31));
                                values[1457] = Some(TermAction::Reduce(31));
                                values[1458] = Some(TermAction::Reduce(32));
                                values[1461] = Some(TermAction::Reduce(32));
                                values[1462] = Some(TermAction::Reduce(32));
                                values[1465] = Some(TermAction::Reduce(32));
                                values[1466] = Some(TermAction::Reduce(32));
                                values[1467] = Some(TermAction::Reduce(32));
                                values[1469] = Some(TermAction::Reduce(32));
                                values[1470] = Some(TermAction::Reduce(32));
                                values[1471] = Some(TermAction::Reduce(32));
                                values[1472] = Some(TermAction::Reduce(32));
                                values[1474] = Some(TermAction::Reduce(32));
                                values[1475] = Some(TermAction::Reduce(32));
                                values[1476] = Some(TermAction::Reduce(32));
                                values[1477] = Some(TermAction::Reduce(32));
                                values[1496] = Some(TermAction::Reduce(32));
                                values[1497] = Some(TermAction::Reduce(32));
                                values[1498] = Some(TermAction::Reduce(32));
                                values[1499] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1500] = Some(TermAction::Reduce(32));
                                values[1501] = Some(TermAction::Reduce(32));
                                values[1502] = Some(TermAction::Reduce(32));
                                values[1503] = Some(TermAction::Reduce(32));
                                values[1504] = Some(TermAction::Reduce(33));
                                values[1507] = Some(TermAction::Reduce(33));
                                values[1508] = Some(TermAction::Reduce(33));
                                values[1511] = Some(TermAction::Reduce(33));
                                values[1512] = Some(TermAction::Reduce(33));
                                values[1513] = Some(TermAction::Reduce(33));
                                values[1515] = Some(TermAction::Reduce(33));
                                values[1516] = Some(TermAction::Reduce(33));
                                values[1517] = Some(TermAction::Reduce(33));
                                values[1518] = Some(TermAction::Reduce(33));
                                values[1520] = Some(TermAction::Reduce(33));
                                values[1521] = Some(TermAction::Reduce(33));
                                values[1522] = Some(TermAction::Reduce(33));
                                values[1523] = Some(TermAction::Reduce(33));
                                values[1542] = Some(TermAction::Reduce(33));
                                values[1543] = Some(TermAction::Reduce(33));
                                values[1544] = Some(TermAction::Reduce(33));
                                values[1545] = Some(TermAction::Reduce(33));
                                values[1546] = Some(TermAction::Reduce(33));
                                values[1547] = Some(TermAction::Reduce(33));
                                values[1548] = Some(TermAction::Reduce(33));
                                values[1549] = Some(TermAction::Reduce(33));
                                values[1550] = Some(TermAction::Reduce(34));
                                values[1553] = Some(TermAction::Reduce(34));
                                values[1554] = Some(TermAction::Reduce(34));
                                values[1557] = Some(TermAction::Reduce(34));
                                values[1558] = Some(TermAction::Reduce(34));
                                values[1559] = Some(TermAction::Reduce(34));
                                values[1561] = Some(TermAction::Reduce(34));
                                values[1562] = Some(TermAction::Reduce(34));
                                values[1563] = Some(TermAction::Reduce(34));
                                values[1564] = Some(TermAction::Reduce(34));
                                values[1566] = Some(TermAction::Reduce(34));
                                values[1567] = Some(TermAction::Reduce(34));
                                values[1568] = Some(TermAction::Reduce(34));
                                values[1569] = Some(TermAction::Reduce(34));
                                values[1588] = Some(TermAction::Reduce(34));
                                values[1589] = Some(TermAction::Reduce(34));
                                values[1590] = Some(TermAction::Reduce(34));
                                values[1591] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1592] = Some(TermAction::Reduce(34));
                                values[1593] = Some(TermAction::Reduce(34));
                                values[1594] = Some(TermAction::Reduce(34));
                                values[1595] = Some(TermAction::Reduce(34));
                                values[1596] = Some(TermAction::Reduce(35));
                                values[1599] = Some(TermAction::Reduce(35));
                                values[1600] = Some(TermAction::Reduce(35));
                                values[1603] = Some(TermAction::Reduce(35));
                                values[1604] = Some(TermAction::Reduce(35));
                                values[1605] = Some(TermAction::Reduce(35));
                                values[1607] = Some(TermAction::Reduce(35));
                                values[1608] = Some(TermAction::Reduce(35));
                                values[1609] = Some(TermAction::Reduce(35));
                                values[1610] = Some(TermAction::Reduce(35));
                                values[1612] = Some(TermAction::Reduce(35));
                                values[1613] = Some(TermAction::Reduce(35));
                                values[1614] = Some(TermAction::Reduce(35));
                                values[1615] = Some(TermAction::Reduce(35));
                                values[1634] = Some(TermAction::Reduce(35));
                                values[1635] = Some(TermAction::Reduce(35));
                                values[1636] = Some(TermAction::Reduce(35));
                                values[1637] = Some(TermAction::Reduce(35));
                                values[1638] = Some(TermAction::Reduce(35));
                                values[1639] = Some(TermAction::Reduce(35));
                                values[1640] = Some(TermAction::Reduce(35));
                                values[1641] = Some(TermAction::Reduce(35));
                                values[1642] = Some(TermAction::Reduce(36));
                                values[1645] = Some(TermAction::Reduce(36));
                                values[1646] = Some(TermAction::Reduce(36));
                                values[1649] = Some(TermAction::Reduce(36));
                                values[1650] = Some(TermAction::Reduce(36));
                                values[1651] = Some(TermAction::Reduce(36));
                                values[1653] = Some(TermAction::Reduce(36));
                                values[1654] = Some(TermAction::Reduce(36));
                                values[1655] = Some(TermAction::Reduce(36));
                                values[1656] = Some(TermAction::Reduce(36));
                                values[1658] = Some(TermAction::Reduce(36));
                                values[1659] = Some(TermAction::Reduce(36));
                                values[1660] = Some(TermAction::Reduce(36));
                                values[1661] = Some(TermAction::Reduce(36));
                                values[1680] = Some(TermAction::Reduce(36));
                                values[1681] = Some(TermAction::Reduce(36));
                                values[1682] = Some(TermAction::Reduce(36));
                                values[1683] = Some(TermAction::Reduce(36));
                                values[1684] = Some(TermAction::Reduce(36));
                                values[1685] = Some(TermAction::Reduce(36));
                                values[1686] = Some(TermAction::Reduce(36));
                                values[1687] = Some(TermAction::Reduce(36));
                                values[1688] = Some(TermAction::Reduce(28));
                                values[1691] = Some(TermAction::Reduce(28));
                                values[1692] = Some(TermAction::Reduce(28));
                                values[1695] = Some(TermAction::Reduce(28));
                                values[1696] = Some(TermAction::Reduce(28));
                                values[1697] = Some(TermAction::Reduce(28));
                                values[1699] = Some(TermAction::Reduce(28));
                                values[1700] = Some(TermAction::Reduce(28));
                                values[1701] = Some(TermAction::Reduce(28));
                                values[1702] = Some(TermAction::Reduce(28));
                                values[1704] = Some(TermAction::Reduce(28));
                                values[1705] = Some(TermAction::Reduce(28));
                                values[1706] = Some(TermAction::Reduce(28));
                                values[1707] = Some(TermAction::Reduce(28));
                                values[1726] = Some(TermAction::Reduce(28));
                                values[1727] = Some(TermAction::Reduce(28));
                                values[1728] = Some(TermAction::Reduce(28));
                                values[1729] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1730] = Some(TermAction::Reduce(28));
                                values[1731] = Some(TermAction::Reduce(28));
                                values[1732] = Some(TermAction::Reduce(28));
                                values[1733] = Some(TermAction::Reduce(28));
                                values[1734] = Some(TermAction::Reduce(29));
                                values[1737] = Some(TermAction::Reduce(29));
                                values[1738] = Some(TermAction::Reduce(29));
                                values[1741] = Some(TermAction::Reduce(29));
                                values[1742] = Some(TermAction::Reduce(29));
                                values[1743] = Some(TermAction::Reduce(29));
                                values[1745] = Some(TermAction::Reduce(29));
                                values[1746] = Some(TermAction::Reduce(29));
                                values[1747] = Some(TermAction::Reduce(29));
                                values[1748] = Some(TermAction::Reduce(29));
                                values[1750] = Some(TermAction::Reduce(29));
                                values[1751] = Some(TermAction::Reduce(29));
                                values[1752] = Some(TermAction::Reduce(29));
                                values[1753] = Some(TermAction::Reduce(29));
                                values[1772] = Some(TermAction::Reduce(29));
                                values[1773] = Some(TermAction::Reduce(29));
                                values[1774] = Some(TermAction::Reduce(29));
                                values[1775] = Some(TermAction::Reduce(29));
                                values[1776] = Some(TermAction::Reduce(29));
                                values[1777] = Some(TermAction::Reduce(29));
                                values[1778] = Some(TermAction::Reduce(29));
                                values[1779] = Some(TermAction::Reduce(29));
                                values[1780] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[1787] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[1788] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1791] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[1792] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1793] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1794] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1797] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[1799] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1800] = Some(TermAction::Reduce(44));
                                values[1803] = Some(TermAction::Reduce(44));
                                values[1804] = Some(TermAction::Reduce(44));
                                values[1807] = Some(TermAction::Reduce(44));
                                values[1808] = Some(TermAction::Reduce(44));
                                values[1809] = Some(TermAction::Reduce(44));
                                values[1811] = Some(TermAction::Reduce(44));
                                values[1812] = Some(TermAction::Reduce(44));
                                values[1813] = Some(TermAction::Reduce(44));
                                values[1814] = Some(TermAction::Reduce(44));
                                values[1816] = Some(TermAction::Reduce(44));
                                values[1817] = Some(TermAction::Reduce(44));
                                values[1818] = Some(TermAction::Reduce(44));
                                values[1819] = Some(TermAction::Reduce(44));
                                values[1838] = Some(TermAction::Reduce(44));
                                values[1839] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[1840] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1841] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1842] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1843] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, true)),
                                );
                                values[1844] = Some(TermAction::Reduce(44));
                                values[1845] = Some(TermAction::Reduce(44));
                                values[1846] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[1849] = Some(TermAction::Reduce(122));
                                values[1853] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[1854] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1857] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[1858] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1859] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1860] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1863] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[1864] = Some(TermAction::Reduce(122));
                                values[1865] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1866] = Some(TermAction::Reduce(121));
                                values[1869] = Some(TermAction::Reduce(121));
                                values[1873] = Some(TermAction::Reduce(121));
                                values[1874] = Some(TermAction::Reduce(121));
                                values[1877] = Some(TermAction::Reduce(121));
                                values[1878] = Some(TermAction::Reduce(121));
                                values[1879] = Some(TermAction::Reduce(121));
                                values[1880] = Some(TermAction::Reduce(121));
                                values[1883] = Some(TermAction::Reduce(121));
                                values[1884] = Some(TermAction::Reduce(121));
                                values[1885] = Some(TermAction::Reduce(121));
                                values[1905] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[1906] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1907] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1908] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1909] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, true)),
                                );
                                values[1910] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1911] = Some(TermAction::Reduce(124));
                                values[1926] = Some(TermAction::Reduce(124));
                                values[1927] = Some(
                                    TermAction::Shift(ShiftTarget::new(60, false)),
                                );
                                values[1942] = Some(TermAction::Reduce(126));
                                values[1943] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[1946] = Some(TermAction::Reduce(123));
                                values[1950] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[1951] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1954] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[1955] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1956] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1957] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1960] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[1961] = Some(TermAction::Reduce(123));
                                values[1962] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1963] = Some(TermAction::Reduce(125));
                                values[1978] = Some(TermAction::Reduce(125));
                                values[1979] = Some(
                                    TermAction::Shift(ShiftTarget::new(63, false)),
                                );
                                values[1980] = Some(TermAction::Reduce(38));
                                values[1983] = Some(TermAction::Reduce(38));
                                values[1984] = Some(TermAction::Reduce(38));
                                values[1987] = Some(TermAction::Reduce(38));
                                values[1988] = Some(TermAction::Reduce(38));
                                values[1989] = Some(TermAction::Reduce(38));
                                values[1991] = Some(TermAction::Reduce(38));
                                values[1992] = Some(TermAction::Reduce(38));
                                values[1993] = Some(TermAction::Reduce(38));
                                values[1994] = Some(TermAction::Reduce(38));
                                values[1996] = Some(TermAction::Reduce(38));
                                values[1997] = Some(TermAction::Reduce(38));
                                values[1998] = Some(TermAction::Reduce(38));
                                values[1999] = Some(TermAction::Reduce(38));
                                values[2018] = Some(TermAction::Reduce(38));
                                values[2019] = Some(TermAction::Reduce(38));
                                values[2020] = Some(TermAction::Reduce(38));
                                values[2021] = Some(TermAction::Reduce(38));
                                values[2022] = Some(TermAction::Reduce(38));
                                values[2023] = Some(TermAction::Reduce(38));
                                values[2024] = Some(TermAction::Reduce(38));
                                values[2025] = Some(TermAction::Reduce(38));
                                values[2026] = Some(
                                    TermAction::Shift(ShiftTarget::new(65, false)),
                                );
                                values[2035] = Some(TermAction::Reduce(128));
                                values[2056] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[2057] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[2058] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[2059] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[2060] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, true)),
                                );
                                values[2061] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[2062] = Some(
                                    TermAction::Shift(ShiftTarget::new(77, true)),
                                );
                                values[2063] = Some(
                                    TermAction::Shift(ShiftTarget::new(66, true)),
                                );
                                values[2081] = Some(TermAction::Reduce(127));
                                values[2102] = Some(
                                    TermAction::Shift(ShiftTarget::new(67, false)),
                                );
                                values[2103] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[2108] = Some(
                                    TermAction::Shift(ShiftTarget::new(72, true)),
                                );
                                values[2109] = Some(TermAction::Reduce(47));
                                values[2110] = Some(TermAction::Reduce(130));
                                values[2119] = Some(TermAction::Reduce(130));
                                values[2142] = Some(
                                    TermAction::Shift(ShiftTarget::new(68, true)),
                                );
                                values[2143] = Some(TermAction::Reduce(129));
                                values[2152] = Some(TermAction::Reduce(129));
                                values[2153] = Some(TermAction::Reduce(53));
                                values[2162] = Some(TermAction::Reduce(53));
                                values[2163] = Some(TermAction::Reduce(130));
                                values[2172] = Some(TermAction::Reduce(130));
                                values[2195] = Some(
                                    TermAction::Shift(ShiftTarget::new(68, true)),
                                );
                                values[2196] = Some(TermAction::Reduce(54));
                                values[2205] = Some(TermAction::Reduce(54));
                                values[2206] = Some(TermAction::Reduce(51));
                                values[2207] = Some(
                                    TermAction::Shift(ShiftTarget::new(74, false)),
                                );
                                values[2216] = Some(TermAction::Reduce(48));
                                values[2217] = Some(
                                    TermAction::Shift(ShiftTarget::new(75, true)),
                                );
                                values[2262] = Some(
                                    TermAction::Shift(ShiftTarget::new(76, true)),
                                );
                                values[2263] = Some(TermAction::Reduce(49));
                                values[2264] = Some(TermAction::Reduce(52));
                                values[2265] = Some(TermAction::Reduce(50));
                                values[2266] = Some(
                                    TermAction::Shift(ShiftTarget::new(79, false)),
                                );
                                values[2267] = Some(TermAction::Reduce(45));
                                values[2270] = Some(TermAction::Reduce(45));
                                values[2271] = Some(TermAction::Reduce(45));
                                values[2274] = Some(TermAction::Reduce(45));
                                values[2275] = Some(TermAction::Reduce(45));
                                values[2276] = Some(TermAction::Reduce(45));
                                values[2278] = Some(TermAction::Reduce(45));
                                values[2279] = Some(TermAction::Reduce(45));
                                values[2280] = Some(TermAction::Reduce(45));
                                values[2281] = Some(TermAction::Reduce(45));
                                values[2283] = Some(TermAction::Reduce(45));
                                values[2284] = Some(TermAction::Reduce(45));
                                values[2285] = Some(TermAction::Reduce(45));
                                values[2286] = Some(TermAction::Reduce(45));
                                values[2305] = Some(TermAction::Reduce(45));
                                values[2306] = Some(TermAction::Reduce(45));
                                values[2307] = Some(TermAction::Reduce(45));
                                values[2308] = Some(TermAction::Reduce(45));
                                values[2309] = Some(TermAction::Reduce(45));
                                values[2310] = Some(TermAction::Reduce(45));
                                values[2311] = Some(TermAction::Reduce(45));
                                values[2312] = Some(TermAction::Reduce(45));
                                values[2313] = Some(TermAction::Reduce(46));
                                values[2314] = Some(TermAction::Reduce(14));
                                values[2317] = Some(TermAction::Reduce(14));
                                values[2318] = Some(TermAction::Reduce(14));
                                values[2321] = Some(TermAction::Reduce(14));
                                values[2322] = Some(TermAction::Reduce(14));
                                values[2325] = Some(TermAction::Reduce(14));
                                values[2326] = Some(TermAction::Reduce(14));
                                values[2327] = Some(TermAction::Reduce(14));
                                values[2328] = Some(TermAction::Reduce(14));
                                values[2330] = Some(TermAction::Reduce(14));
                                values[2331] = Some(TermAction::Reduce(14));
                                values[2333] = Some(TermAction::Reduce(14));
                                values[2352] = Some(TermAction::Reduce(14));
                                values[2359] = Some(TermAction::Reduce(14));
                                values[2360] = Some(TermAction::Reduce(13));
                                values[2363] = Some(TermAction::Reduce(13));
                                values[2364] = Some(TermAction::Reduce(13));
                                values[2367] = Some(TermAction::Reduce(13));
                                values[2368] = Some(TermAction::Reduce(13));
                                values[2371] = Some(TermAction::Reduce(13));
                                values[2372] = Some(TermAction::Reduce(13));
                                values[2373] = Some(TermAction::Reduce(13));
                                values[2374] = Some(TermAction::Reduce(13));
                                values[2376] = Some(TermAction::Reduce(13));
                                values[2377] = Some(TermAction::Reduce(13));
                                values[2379] = Some(TermAction::Reduce(13));
                                values[2398] = Some(TermAction::Reduce(13));
                                values[2399] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[2400] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[2401] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[2402] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[2403] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, true)),
                                );
                                values[2404] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[2405] = Some(TermAction::Reduce(13));
                                values[2406] = Some(
                                    TermAction::Shift(ShiftTarget::new(84, false)),
                                );
                                values[2441] = Some(
                                    TermAction::Shift(ShiftTarget::new(109, false)),
                                );
                                values[2448] = Some(
                                    TermAction::Shift(ShiftTarget::new(110, true)),
                                );
                                values[2449] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, true)),
                                );
                                values[2452] = Some(TermAction::Reduce(109));
                                values[2453] = Some(TermAction::Reduce(109));
                                values[2456] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2457] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[2460] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[2461] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[2462] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[2463] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[2465] = Some(TermAction::Reduce(109));
                                values[2466] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[2468] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[2487] = Some(TermAction::Reduce(109));
                                values[2494] = Some(TermAction::Reduce(109));
                                values[2495] = Some(TermAction::Reduce(4));
                                values[2530] = Some(TermAction::Reduce(4));
                                values[2537] = Some(TermAction::Reduce(4));
                                values[2538] = Some(TermAction::Reduce(106));
                                values[2541] = Some(TermAction::Reduce(106));
                                values[2542] = Some(TermAction::Reduce(106));
                                values[2545] = Some(TermAction::Reduce(106));
                                values[2546] = Some(TermAction::Reduce(106));
                                values[2549] = Some(TermAction::Reduce(106));
                                values[2550] = Some(TermAction::Reduce(106));
                                values[2551] = Some(TermAction::Reduce(106));
                                values[2552] = Some(TermAction::Reduce(106));
                                values[2554] = Some(TermAction::Reduce(106));
                                values[2555] = Some(TermAction::Reduce(106));
                                values[2557] = Some(TermAction::Reduce(106));
                                values[2576] = Some(TermAction::Reduce(106));
                                values[2583] = Some(TermAction::Reduce(106));
                                values[2584] = Some(TermAction::Reduce(12));
                                values[2587] = Some(TermAction::Reduce(12));
                                values[2588] = Some(TermAction::Reduce(12));
                                values[2591] = Some(TermAction::Reduce(12));
                                values[2592] = Some(TermAction::Reduce(12));
                                values[2595] = Some(TermAction::Reduce(12));
                                values[2596] = Some(TermAction::Reduce(12));
                                values[2597] = Some(TermAction::Reduce(12));
                                values[2598] = Some(TermAction::Reduce(12));
                                values[2600] = Some(TermAction::Reduce(12));
                                values[2601] = Some(TermAction::Reduce(12));
                                values[2603] = Some(TermAction::Reduce(12));
                                values[2622] = Some(TermAction::Reduce(12));
                                values[2623] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[2624] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[2625] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[2626] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[2627] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, true)),
                                );
                                values[2628] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[2629] = Some(TermAction::Reduce(12));
                                values[2630] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, true)),
                                );
                                values[2633] = Some(TermAction::Reduce(108));
                                values[2634] = Some(TermAction::Reduce(108));
                                values[2637] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2638] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[2641] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[2642] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[2643] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[2644] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[2646] = Some(TermAction::Reduce(108));
                                values[2647] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[2649] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[2668] = Some(TermAction::Reduce(108));
                                values[2675] = Some(TermAction::Reduce(108));
                                values[2676] = Some(TermAction::Reduce(107));
                                values[2679] = Some(TermAction::Reduce(107));
                                values[2680] = Some(TermAction::Reduce(107));
                                values[2683] = Some(TermAction::Reduce(107));
                                values[2684] = Some(TermAction::Reduce(107));
                                values[2687] = Some(TermAction::Reduce(107));
                                values[2688] = Some(TermAction::Reduce(107));
                                values[2689] = Some(TermAction::Reduce(107));
                                values[2690] = Some(TermAction::Reduce(107));
                                values[2692] = Some(TermAction::Reduce(107));
                                values[2693] = Some(TermAction::Reduce(107));
                                values[2695] = Some(TermAction::Reduce(107));
                                values[2714] = Some(TermAction::Reduce(107));
                                values[2721] = Some(TermAction::Reduce(107));
                                values[2722] = Some(TermAction::Reduce(113));
                                values[2723] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, false)),
                                );
                                values[2735] = Some(TermAction::Reduce(113));
                                values[2757] = Some(TermAction::Reduce(113));
                                values[2764] = Some(TermAction::Reduce(113));
                                values[2765] = Some(
                                    TermAction::Shift(ShiftTarget::new(92, false)),
                                );
                                values[2768] = Some(
                                    TermAction::Shift(ShiftTarget::new(98, false)),
                                );
                                values[2779] = Some(
                                    TermAction::Shift(ShiftTarget::new(101, true)),
                                );
                                values[2780] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, true)),
                                );
                                values[2791] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[2793] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[2825] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, true)),
                                );
                                values[2826] = Some(TermAction::Reduce(58));
                                values[2829] = Some(TermAction::Reduce(58));
                                values[2830] = Some(TermAction::Reduce(58));
                                values[2837] = Some(TermAction::Reduce(58));
                                values[2839] = Some(TermAction::Reduce(58));
                                values[2842] = Some(TermAction::Reduce(58));
                                values[2864] = Some(TermAction::Reduce(58));
                                values[2871] = Some(TermAction::Reduce(58));
                                values[2872] = Some(TermAction::Reduce(59));
                                values[2875] = Some(TermAction::Reduce(59));
                                values[2876] = Some(TermAction::Reduce(59));
                                values[2883] = Some(TermAction::Reduce(59));
                                values[2885] = Some(TermAction::Reduce(59));
                                values[2888] = Some(TermAction::Reduce(59));
                                values[2910] = Some(TermAction::Reduce(59));
                                values[2917] = Some(TermAction::Reduce(59));
                                values[2918] = Some(TermAction::Reduce(60));
                                values[2921] = Some(TermAction::Reduce(60));
                                values[2922] = Some(TermAction::Reduce(60));
                                values[2929] = Some(TermAction::Reduce(60));
                                values[2931] = Some(TermAction::Reduce(60));
                                values[2934] = Some(TermAction::Reduce(60));
                                values[2956] = Some(TermAction::Reduce(60));
                                values[2963] = Some(TermAction::Reduce(60));
                                values[2964] = Some(TermAction::Reduce(8));
                                values[2965] = Some(TermAction::Reduce(8));
                                values[2977] = Some(TermAction::Reduce(8));
                                values[2999] = Some(TermAction::Reduce(8));
                                values[3006] = Some(TermAction::Reduce(8));
                                values[3007] = Some(TermAction::Reduce(7));
                                values[3008] = Some(TermAction::Reduce(7));
                                values[3020] = Some(TermAction::Reduce(7));
                                values[3042] = Some(TermAction::Reduce(7));
                                values[3049] = Some(TermAction::Reduce(7));
                                values[3050] = Some(
                                    TermAction::Shift(ShiftTarget::new(99, true)),
                                );
                                values[3085] = Some(
                                    TermAction::Shift(ShiftTarget::new(100, true)),
                                );
                                values[3086] = Some(TermAction::Reduce(9));
                                values[3087] = Some(TermAction::Reduce(9));
                                values[3099] = Some(TermAction::Reduce(9));
                                values[3121] = Some(TermAction::Reduce(9));
                                values[3128] = Some(TermAction::Reduce(9));
                                values[3129] = Some(TermAction::Reduce(10));
                                values[3130] = Some(TermAction::Reduce(10));
                                values[3142] = Some(TermAction::Reduce(10));
                                values[3164] = Some(TermAction::Reduce(10));
                                values[3171] = Some(TermAction::Reduce(10));
                                values[3172] = Some(TermAction::Reduce(11));
                                values[3173] = Some(TermAction::Reduce(11));
                                values[3185] = Some(TermAction::Reduce(11));
                                values[3207] = Some(TermAction::Reduce(11));
                                values[3214] = Some(TermAction::Reduce(11));
                                values[3215] = Some(TermAction::Reduce(110));
                                values[3216] = Some(TermAction::Reduce(110));
                                values[3228] = Some(TermAction::Reduce(110));
                                values[3250] = Some(TermAction::Reduce(110));
                                values[3257] = Some(TermAction::Reduce(110));
                                values[3258] = Some(TermAction::Reduce(112));
                                values[3259] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, false)),
                                );
                                values[3271] = Some(TermAction::Reduce(112));
                                values[3293] = Some(TermAction::Reduce(112));
                                values[3300] = Some(TermAction::Reduce(112));
                                values[3301] = Some(TermAction::Reduce(111));
                                values[3302] = Some(TermAction::Reduce(111));
                                values[3314] = Some(TermAction::Reduce(111));
                                values[3336] = Some(TermAction::Reduce(111));
                                values[3343] = Some(TermAction::Reduce(111));
                                values[3344] = Some(TermAction::Reduce(57));
                                values[3357] = Some(
                                    TermAction::Shift(ShiftTarget::new(106, true)),
                                );
                                values[3379] = Some(TermAction::Reduce(57));
                                values[3386] = Some(
                                    TermAction::Shift(ShiftTarget::new(107, true)),
                                );
                                values[3387] = Some(TermAction::Reduce(55));
                                values[3422] = Some(TermAction::Reduce(55));
                                values[3429] = Some(TermAction::Reduce(55));
                                values[3430] = Some(TermAction::Reduce(56));
                                values[3465] = Some(TermAction::Reduce(56));
                                values[3472] = Some(TermAction::Reduce(56));
                                values[3473] = Some(TermAction::Reduce(6));
                                values[3508] = Some(TermAction::Reduce(6));
                                values[3515] = Some(TermAction::Reduce(6));
                                values[3516] = Some(TermAction::Reduce(0));
                                values[3520] = Some(TermAction::Reduce(0));
                                values[3562] = Some(TermAction::Reduce(0));
                                values[3563] = Some(
                                    TermAction::Shift(ShiftTarget::new(111, false)),
                                );
                                values[3564] = Some(TermAction::Reduce(1));
                                values[3568] = Some(TermAction::Reduce(1));
                                values[3610] = Some(TermAction::Reduce(1));
                                values[3611] = Some(TermAction::Reduce(5));
                                values[3646] = Some(TermAction::Reduce(5));
                                values[3653] = Some(TermAction::Reduce(5));
                                values[3654] = Some(
                                    TermAction::Shift(ShiftTarget::new(114, true)),
                                );
                                values[3675] = Some(
                                    TermAction::Shift(ShiftTarget::new(116, false)),
                                );
                                values[3676] = Some(
                                    TermAction::Shift(ShiftTarget::new(124, false)),
                                );
                                values[3677] = Some(
                                    TermAction::Shift(ShiftTarget::new(129, false)),
                                );
                                values[3678] = Some(
                                    TermAction::Shift(ShiftTarget::new(139, false)),
                                );
                                values[3679] = Some(
                                    TermAction::Shift(ShiftTarget::new(145, false)),
                                );
                                values[3680] = Some(
                                    TermAction::Shift(ShiftTarget::new(150, false)),
                                );
                                values[3681] = Some(
                                    TermAction::Shift(ShiftTarget::new(154, false)),
                                );
                                values[3682] = Some(
                                    TermAction::Shift(ShiftTarget::new(158, false)),
                                );
                                values[3683] = Some(
                                    TermAction::Shift(ShiftTarget::new(162, false)),
                                );
                                values[3684] = Some(
                                    TermAction::Shift(ShiftTarget::new(166, true)),
                                );
                                values[3686] = Some(
                                    TermAction::Shift(ShiftTarget::new(170, false)),
                                );
                                values[3687] = Some(
                                    TermAction::Shift(ShiftTarget::new(175, false)),
                                );
                                values[3689] = Some(
                                    TermAction::Shift(ShiftTarget::new(180, true)),
                                );
                                values[3690] = Some(
                                    TermAction::Shift(ShiftTarget::new(184, false)),
                                );
                                values[3691] = Some(
                                    TermAction::Shift(ShiftTarget::new(203, false)),
                                );
                                values[3699] = Some(
                                    TermAction::Shift(ShiftTarget::new(208, true)),
                                );
                                values[3700] = Some(
                                    TermAction::Shift(ShiftTarget::new(115, false)),
                                );
                                values[3701] = Some(TermAction::Reduce(101));
                                values[3705] = Some(TermAction::Reduce(101));
                                values[3747] = Some(TermAction::Reduce(101));
                                values[3748] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, true)),
                                );
                                values[3759] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[3761] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[3793] = Some(
                                    TermAction::Shift(ShiftTarget::new(117, true)),
                                );
                                values[3794] = Some(
                                    TermAction::Shift(ShiftTarget::new(118, false)),
                                );
                                values[3795] = Some(TermAction::Reduce(80));
                                values[3799] = Some(TermAction::Reduce(80));
                                values[3841] = Some(TermAction::Reduce(80));
                                values[3842] = Some(TermAction::Reduce(178));
                                values[3853] = Some(TermAction::Reduce(178));
                                values[3855] = Some(TermAction::Reduce(178));
                                values[3880] = Some(TermAction::Reduce(178));
                                values[3881] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, true)),
                                );
                                values[3892] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[3894] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[3919] = Some(TermAction::Reduce(180));
                                values[3920] = Some(TermAction::Reduce(179));
                                values[3931] = Some(TermAction::Reduce(179));
                                values[3933] = Some(TermAction::Reduce(179));
                                values[3958] = Some(TermAction::Reduce(179));
                                values[3959] = Some(
                                    TermAction::Shift(ShiftTarget::new(123, false)),
                                );
                                values[3960] = Some(TermAction::Reduce(79));
                                values[3964] = Some(TermAction::Reduce(79));
                                values[4006] = Some(TermAction::Reduce(79));
                                values[4007] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, true)),
                                );
                                values[4018] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[4020] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[4052] = Some(
                                    TermAction::Shift(ShiftTarget::new(125, true)),
                                );
                                values[4053] = Some(
                                    TermAction::Shift(ShiftTarget::new(126, false)),
                                );
                                values[4054] = Some(TermAction::Reduce(82));
                                values[4058] = Some(TermAction::Reduce(82));
                                values[4100] = Some(TermAction::Reduce(82));
                                values[4101] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, false)),
                                );
                                values[4102] = Some(TermAction::Reduce(81));
                                values[4106] = Some(TermAction::Reduce(81));
                                values[4148] = Some(TermAction::Reduce(81));
                                values[4149] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4194] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, true)),
                                );
                                values[4195] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4196] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4197] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4198] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4199] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4200] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4201] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4202] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4203] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4204] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4205] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4206] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4207] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4208] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4209] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4210] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4211] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4212] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4213] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4214] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4215] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4216] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4217] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4218] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4219] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4220] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4221] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4222] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4223] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4224] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4225] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4226] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4227] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4228] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4229] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4230] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4231] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4232] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4233] = Some(
                                    TermAction::Shift(ShiftTarget::new(131, false)),
                                );
                                values[4234] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4235] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4236] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4237] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4238] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4239] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4240] = Some(TermAction::Reduce(69));
                                values[4244] = Some(TermAction::Reduce(69));
                                values[4286] = Some(TermAction::Reduce(69));
                                values[4287] = Some(TermAction::Reduce(175));
                                values[4288] = Some(TermAction::Reduce(175));
                                values[4289] = Some(TermAction::Reduce(175));
                                values[4290] = Some(TermAction::Reduce(175));
                                values[4291] = Some(TermAction::Reduce(175));
                                values[4292] = Some(TermAction::Reduce(175));
                                values[4293] = Some(TermAction::Reduce(175));
                                values[4294] = Some(TermAction::Reduce(175));
                                values[4295] = Some(TermAction::Reduce(175));
                                values[4296] = Some(TermAction::Reduce(175));
                                values[4297] = Some(TermAction::Reduce(175));
                                values[4298] = Some(TermAction::Reduce(175));
                                values[4299] = Some(TermAction::Reduce(175));
                                values[4300] = Some(TermAction::Reduce(175));
                                values[4301] = Some(TermAction::Reduce(175));
                                values[4302] = Some(TermAction::Reduce(175));
                                values[4303] = Some(TermAction::Reduce(175));
                                values[4304] = Some(TermAction::Reduce(175));
                                values[4305] = Some(TermAction::Reduce(175));
                                values[4306] = Some(TermAction::Reduce(175));
                                values[4307] = Some(TermAction::Reduce(175));
                                values[4308] = Some(TermAction::Reduce(175));
                                values[4309] = Some(TermAction::Reduce(175));
                                values[4310] = Some(TermAction::Reduce(175));
                                values[4311] = Some(TermAction::Reduce(175));
                                values[4312] = Some(TermAction::Reduce(175));
                                values[4313] = Some(TermAction::Reduce(175));
                                values[4314] = Some(TermAction::Reduce(175));
                                values[4315] = Some(TermAction::Reduce(175));
                                values[4316] = Some(TermAction::Reduce(175));
                                values[4317] = Some(TermAction::Reduce(175));
                                values[4318] = Some(TermAction::Reduce(175));
                                values[4319] = Some(TermAction::Reduce(175));
                                values[4320] = Some(TermAction::Reduce(175));
                                values[4321] = Some(TermAction::Reduce(175));
                                values[4322] = Some(TermAction::Reduce(175));
                                values[4323] = Some(TermAction::Reduce(175));
                                values[4324] = Some(TermAction::Reduce(175));
                                values[4325] = Some(TermAction::Reduce(175));
                                values[4326] = Some(TermAction::Reduce(175));
                                values[4327] = Some(TermAction::Reduce(175));
                                values[4328] = Some(TermAction::Reduce(175));
                                values[4329] = Some(TermAction::Reduce(175));
                                values[4330] = Some(TermAction::Reduce(175));
                                values[4331] = Some(TermAction::Reduce(175));
                                values[4332] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4333] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4334] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4335] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4336] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4337] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4338] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4339] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4340] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4341] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4342] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4343] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4344] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4345] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4346] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4347] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4348] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4349] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4350] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4351] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4352] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4353] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4354] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4355] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4356] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4357] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4358] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4359] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4360] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4361] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4362] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4363] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4364] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4365] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4366] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4367] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4368] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4369] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4370] = Some(TermAction::Reduce(177));
                                values[4371] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4372] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4373] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4374] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4375] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4376] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, true)),
                                );
                                values[4377] = Some(TermAction::Reduce(176));
                                values[4378] = Some(TermAction::Reduce(176));
                                values[4379] = Some(TermAction::Reduce(176));
                                values[4380] = Some(TermAction::Reduce(176));
                                values[4381] = Some(TermAction::Reduce(176));
                                values[4382] = Some(TermAction::Reduce(176));
                                values[4383] = Some(TermAction::Reduce(176));
                                values[4384] = Some(TermAction::Reduce(176));
                                values[4385] = Some(TermAction::Reduce(176));
                                values[4386] = Some(TermAction::Reduce(176));
                                values[4387] = Some(TermAction::Reduce(176));
                                values[4388] = Some(TermAction::Reduce(176));
                                values[4389] = Some(TermAction::Reduce(176));
                                values[4390] = Some(TermAction::Reduce(176));
                                values[4391] = Some(TermAction::Reduce(176));
                                values[4392] = Some(TermAction::Reduce(176));
                                values[4393] = Some(TermAction::Reduce(176));
                                values[4394] = Some(TermAction::Reduce(176));
                                values[4395] = Some(TermAction::Reduce(176));
                                values[4396] = Some(TermAction::Reduce(176));
                                values[4397] = Some(TermAction::Reduce(176));
                                values[4398] = Some(TermAction::Reduce(176));
                                values[4399] = Some(TermAction::Reduce(176));
                                values[4400] = Some(TermAction::Reduce(176));
                                values[4401] = Some(TermAction::Reduce(176));
                                values[4402] = Some(TermAction::Reduce(176));
                                values[4403] = Some(TermAction::Reduce(176));
                                values[4404] = Some(TermAction::Reduce(176));
                                values[4405] = Some(TermAction::Reduce(176));
                                values[4406] = Some(TermAction::Reduce(176));
                                values[4407] = Some(TermAction::Reduce(176));
                                values[4408] = Some(TermAction::Reduce(176));
                                values[4409] = Some(TermAction::Reduce(176));
                                values[4410] = Some(TermAction::Reduce(176));
                                values[4411] = Some(TermAction::Reduce(176));
                                values[4412] = Some(TermAction::Reduce(176));
                                values[4413] = Some(TermAction::Reduce(176));
                                values[4414] = Some(TermAction::Reduce(176));
                                values[4415] = Some(TermAction::Reduce(176));
                                values[4416] = Some(TermAction::Reduce(176));
                                values[4417] = Some(TermAction::Reduce(176));
                                values[4418] = Some(TermAction::Reduce(176));
                                values[4419] = Some(TermAction::Reduce(176));
                                values[4420] = Some(TermAction::Reduce(176));
                                values[4421] = Some(TermAction::Reduce(176));
                                values[4422] = Some(
                                    TermAction::Shift(ShiftTarget::new(136, false)),
                                );
                                values[4423] = Some(TermAction::Reduce(68));
                                values[4427] = Some(TermAction::Reduce(68));
                                values[4469] = Some(TermAction::Reduce(68));
                                values[4470] = Some(
                                    TermAction::Shift(ShiftTarget::new(138, false)),
                                );
                                values[4471] = Some(TermAction::Reduce(70));
                                values[4475] = Some(TermAction::Reduce(70));
                                values[4517] = Some(TermAction::Reduce(70));
                                values[4518] = Some(
                                    TermAction::Shift(ShiftTarget::new(140, true)),
                                );
                                values[4563] = Some(
                                    TermAction::Shift(ShiftTarget::new(143, true)),
                                );
                                values[4564] = Some(
                                    TermAction::Shift(ShiftTarget::new(106, true)),
                                );
                                values[4586] = Some(TermAction::Reduce(57));
                                values[4593] = Some(
                                    TermAction::Shift(ShiftTarget::new(107, true)),
                                );
                                values[4594] = Some(
                                    TermAction::Shift(ShiftTarget::new(142, false)),
                                );
                                values[4595] = Some(TermAction::Reduce(71));
                                values[4599] = Some(TermAction::Reduce(71));
                                values[4641] = Some(TermAction::Reduce(71));
                                values[4642] = Some(
                                    TermAction::Shift(ShiftTarget::new(144, false)),
                                );
                                values[4643] = Some(TermAction::Reduce(72));
                                values[4647] = Some(TermAction::Reduce(72));
                                values[4689] = Some(TermAction::Reduce(72));
                                values[4690] = Some(
                                    TermAction::Shift(ShiftTarget::new(146, true)),
                                );
                                values[4735] = Some(
                                    TermAction::Shift(ShiftTarget::new(148, true)),
                                );
                                values[4736] = Some(
                                    TermAction::Shift(ShiftTarget::new(147, false)),
                                );
                                values[4737] = Some(TermAction::Reduce(73));
                                values[4741] = Some(TermAction::Reduce(73));
                                values[4783] = Some(TermAction::Reduce(73));
                                values[4784] = Some(
                                    TermAction::Shift(ShiftTarget::new(149, false)),
                                );
                                values[4785] = Some(TermAction::Reduce(74));
                                values[4789] = Some(TermAction::Reduce(74));
                                values[4831] = Some(TermAction::Reduce(74));
                                values[4832] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4833] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4834] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4835] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4836] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4837] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4838] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4839] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4840] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4841] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4842] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4843] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4844] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4845] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4846] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4847] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4848] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4849] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4850] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4851] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4852] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4853] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4854] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4855] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4856] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4857] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4858] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4859] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4860] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4861] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4862] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4863] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4864] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4865] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4866] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4867] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4868] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4869] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4870] = Some(
                                    TermAction::Shift(ShiftTarget::new(151, false)),
                                );
                                values[4871] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4872] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4873] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4874] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4875] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4876] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4877] = Some(TermAction::Reduce(76));
                                values[4881] = Some(TermAction::Reduce(76));
                                values[4923] = Some(TermAction::Reduce(76));
                                values[4924] = Some(
                                    TermAction::Shift(ShiftTarget::new(153, false)),
                                );
                                values[4925] = Some(TermAction::Reduce(75));
                                values[4929] = Some(TermAction::Reduce(75));
                                values[4971] = Some(TermAction::Reduce(75));
                                values[4972] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4973] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4974] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4975] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4976] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4977] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4978] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4979] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4980] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4981] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4982] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4983] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4984] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4985] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4986] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4987] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4988] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4989] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4990] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4991] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4992] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4993] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4994] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4995] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4996] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4997] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4998] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4999] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5000] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5001] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5002] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5003] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5004] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5005] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5006] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5007] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5008] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5009] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5010] = Some(
                                    TermAction::Shift(ShiftTarget::new(155, false)),
                                );
                                values[5011] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5012] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5013] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5014] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5015] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5016] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5017] = Some(TermAction::Reduce(78));
                                values[5021] = Some(TermAction::Reduce(78));
                                values[5063] = Some(TermAction::Reduce(78));
                                values[5064] = Some(
                                    TermAction::Shift(ShiftTarget::new(157, false)),
                                );
                                values[5065] = Some(TermAction::Reduce(77));
                                values[5069] = Some(TermAction::Reduce(77));
                                values[5111] = Some(TermAction::Reduce(77));
                                values[5112] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5113] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5114] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5115] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5116] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5117] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5118] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5119] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5120] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5121] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5122] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5123] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5124] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5125] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5126] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5127] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5128] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5129] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5130] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5131] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5132] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5133] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5134] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5135] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5136] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5137] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5138] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5139] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5140] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5141] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5142] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5143] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5144] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5145] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5146] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5147] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5148] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5149] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5150] = Some(
                                    TermAction::Shift(ShiftTarget::new(159, false)),
                                );
                                values[5151] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5152] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5153] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5154] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5155] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5156] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5157] = Some(TermAction::Reduce(86));
                                values[5161] = Some(TermAction::Reduce(86));
                                values[5203] = Some(TermAction::Reduce(86));
                                values[5204] = Some(
                                    TermAction::Shift(ShiftTarget::new(161, false)),
                                );
                                values[5205] = Some(TermAction::Reduce(85));
                                values[5209] = Some(TermAction::Reduce(85));
                                values[5251] = Some(TermAction::Reduce(85));
                                values[5252] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5253] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5254] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5255] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5256] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5257] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5258] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5259] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5260] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5261] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5262] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5263] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5264] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5265] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5266] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5267] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5268] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5269] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5270] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5271] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5272] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5273] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5274] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5275] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5276] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5277] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5278] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5279] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5280] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5281] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5282] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5283] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5284] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5285] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5286] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5287] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5288] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5289] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5290] = Some(
                                    TermAction::Shift(ShiftTarget::new(163, false)),
                                );
                                values[5291] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5292] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5293] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5294] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5295] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5296] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5297] = Some(TermAction::Reduce(88));
                                values[5301] = Some(TermAction::Reduce(88));
                                values[5343] = Some(TermAction::Reduce(88));
                                values[5344] = Some(
                                    TermAction::Shift(ShiftTarget::new(165, false)),
                                );
                                values[5345] = Some(TermAction::Reduce(87));
                                values[5349] = Some(TermAction::Reduce(87));
                                values[5391] = Some(TermAction::Reduce(87));
                                values[5392] = Some(
                                    TermAction::Shift(ShiftTarget::new(167, false)),
                                );
                                values[5399] = Some(
                                    TermAction::Shift(ShiftTarget::new(168, true)),
                                );
                                values[5400] = Some(TermAction::Reduce(89));
                                values[5404] = Some(TermAction::Reduce(89));
                                values[5446] = Some(TermAction::Reduce(89));
                                values[5447] = Some(
                                    TermAction::Shift(ShiftTarget::new(169, false)),
                                );
                                values[5448] = Some(TermAction::Reduce(90));
                                values[5452] = Some(TermAction::Reduce(90));
                                values[5494] = Some(TermAction::Reduce(90));
                                values[5495] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, true)),
                                );
                                values[5506] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[5508] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[5540] = Some(
                                    TermAction::Shift(ShiftTarget::new(171, true)),
                                );
                                values[5541] = Some(
                                    TermAction::Shift(ShiftTarget::new(172, false)),
                                );
                                values[5542] = Some(TermAction::Reduce(84));
                                values[5546] = Some(TermAction::Reduce(84));
                                values[5588] = Some(TermAction::Reduce(84));
                                values[5589] = Some(
                                    TermAction::Shift(ShiftTarget::new(174, false)),
                                );
                                values[5590] = Some(TermAction::Reduce(83));
                                values[5594] = Some(TermAction::Reduce(83));
                                values[5636] = Some(TermAction::Reduce(83));
                                values[5637] = Some(
                                    TermAction::Shift(ShiftTarget::new(176, true)),
                                );
                                values[5682] = Some(
                                    TermAction::Shift(ShiftTarget::new(178, true)),
                                );
                                values[5683] = Some(
                                    TermAction::Shift(ShiftTarget::new(177, false)),
                                );
                                values[5684] = Some(TermAction::Reduce(91));
                                values[5688] = Some(TermAction::Reduce(91));
                                values[5730] = Some(TermAction::Reduce(91));
                                values[5731] = Some(
                                    TermAction::Shift(ShiftTarget::new(179, false)),
                                );
                                values[5732] = Some(TermAction::Reduce(92));
                                values[5736] = Some(TermAction::Reduce(92));
                                values[5778] = Some(TermAction::Reduce(92));
                                values[5779] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5780] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5781] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5782] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5783] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5784] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5785] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5786] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5787] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5788] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5789] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5790] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5791] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5792] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5793] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5794] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5795] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5796] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5797] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5798] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5799] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5800] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5801] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5802] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5803] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5804] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5805] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5806] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5807] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5808] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5809] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5810] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5811] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5812] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5813] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5814] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5815] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5816] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5817] = Some(
                                    TermAction::Shift(ShiftTarget::new(181, false)),
                                );
                                values[5818] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5819] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5820] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5821] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5822] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5823] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[5824] = Some(TermAction::Reduce(94));
                                values[5828] = Some(TermAction::Reduce(94));
                                values[5870] = Some(TermAction::Reduce(94));
                                values[5871] = Some(
                                    TermAction::Shift(ShiftTarget::new(183, false)),
                                );
                                values[5872] = Some(TermAction::Reduce(93));
                                values[5876] = Some(TermAction::Reduce(93));
                                values[5918] = Some(TermAction::Reduce(93));
                                values[5919] = Some(
                                    TermAction::Shift(ShiftTarget::new(185, true)),
                                );
                                values[5964] = Some(
                                    TermAction::Shift(ShiftTarget::new(201, true)),
                                );
                                values[5965] = Some(
                                    TermAction::Shift(ShiftTarget::new(186, false)),
                                );
                                values[5986] = Some(
                                    TermAction::Shift(ShiftTarget::new(200, false)),
                                );
                                values[5987] = Some(
                                    TermAction::Shift(ShiftTarget::new(187, true)),
                                );
                                values[5994] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[5995] = Some(
                                    TermAction::Shift(ShiftTarget::new(188, false)),
                                );
                                values[5998] = Some(
                                    TermAction::Shift(ShiftTarget::new(189, true)),
                                );
                                values[6000] = Some(
                                    TermAction::Shift(ShiftTarget::new(192, true)),
                                );
                                values[6006] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[6032] = Some(
                                    TermAction::Shift(ShiftTarget::new(195, true)),
                                );
                                values[6033] = Some(TermAction::Reduce(61));
                                values[6034] = Some(TermAction::Reduce(62));
                                values[6035] = Some(TermAction::Reduce(63));
                                values[6061] = Some(
                                    TermAction::Shift(ShiftTarget::new(190, false)),
                                );
                                values[6062] = Some(
                                    TermAction::Shift(ShiftTarget::new(191, true)),
                                );
                                values[6063] = Some(TermAction::Reduce(66));
                                values[6064] = Some(TermAction::Reduce(64));
                                values[6090] = Some(
                                    TermAction::Shift(ShiftTarget::new(193, false)),
                                );
                                values[6091] = Some(
                                    TermAction::Shift(ShiftTarget::new(194, true)),
                                );
                                values[6092] = Some(TermAction::Reduce(65));
                                values[6093] = Some(TermAction::Reduce(99));
                                values[6097] = Some(TermAction::Reduce(99));
                                values[6139] = Some(TermAction::Reduce(99));
                                values[6140] = Some(TermAction::Reduce(67));
                                values[6141] = Some(TermAction::Reduce(98));
                                values[6145] = Some(TermAction::Reduce(98));
                                values[6187] = Some(TermAction::Reduce(98));
                                values[6188] = Some(TermAction::Reduce(97));
                                values[6192] = Some(TermAction::Reduce(97));
                                values[6234] = Some(TermAction::Reduce(97));
                                values[6235] = Some(
                                    TermAction::Shift(ShiftTarget::new(202, false)),
                                );
                                values[6236] = Some(TermAction::Reduce(100));
                                values[6240] = Some(TermAction::Reduce(100));
                                values[6282] = Some(TermAction::Reduce(100));
                                values[6283] = Some(
                                    TermAction::Shift(ShiftTarget::new(204, true)),
                                );
                                values[6328] = Some(
                                    TermAction::Shift(ShiftTarget::new(206, true)),
                                );
                                values[6329] = Some(
                                    TermAction::Shift(ShiftTarget::new(205, false)),
                                );
                                values[6330] = Some(TermAction::Reduce(95));
                                values[6334] = Some(TermAction::Reduce(95));
                                values[6376] = Some(TermAction::Reduce(95));
                                values[6377] = Some(
                                    TermAction::Shift(ShiftTarget::new(207, false)),
                                );
                                values[6378] = Some(TermAction::Reduce(96));
                                values[6382] = Some(TermAction::Reduce(96));
                                values[6424] = Some(TermAction::Reduce(96));
                                values[6425] = Some(
                                    TermAction::Shift(ShiftTarget::new(209, false)),
                                );
                                values[6426] = Some(TermAction::Reduce(102));
                                values[6430] = Some(TermAction::Reduce(102));
                                values[6472] = Some(TermAction::Reduce(102));
                                values[6473] = Some(TermAction::Reduce(103));
                                values[6477] = Some(TermAction::Reduce(103));
                                values[6519] = Some(TermAction::Reduce(103));
                                values[6520] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, true)),
                                );
                                values[6524] = Some(
                                    TermAction::Shift(ShiftTarget::new(113, false)),
                                );
                                values[6566] = Some(TermAction::Reduce(181));
                                values[6567] = Some(TermAction::Reduce(182));
                                values[6568] = Some(
                                    TermAction::Shift(ShiftTarget::new(214, true)),
                                );
                                values
                            },
                            spans: &[
                                (0, 47, 1),
                                (1, 0, 5),
                                (6, 2, 14),
                                (20, 2, 1),
                                (21, 2, 1),
                                (22, 0, 46),
                                (68, 0, 46),
                                (114, 0, 46),
                                (160, 0, 46),
                                (206, 0, 46),
                                (252, 0, 0),
                                (252, 0, 20),
                                (272, 0, 46),
                                (318, 0, 46),
                                (364, 0, 46),
                                (410, 0, 46),
                                (456, 0, 46),
                                (502, 0, 46),
                                (548, 0, 46),
                                (594, 0, 46),
                                (640, 0, 45),
                                (685, 0, 46),
                                (731, 0, 21),
                                (752, 0, 21),
                                (773, 0, 45),
                                (818, 11, 35),
                                (853, 0, 21),
                                (874, 0, 21),
                                (895, 0, 45),
                                (940, 13, 33),
                                (973, 0, 21),
                                (994, 0, 21),
                                (1015, 20, 1),
                                (1016, 0, 46),
                                (1062, 0, 21),
                                (1083, 0, 21),
                                (1104, 0, 21),
                                (1125, 20, 1),
                                (1126, 0, 46),
                                (1172, 0, 46),
                                (1218, 9, 36),
                                (1254, 0, 20),
                                (1274, 18, 1),
                                (1275, 0, 46),
                                (1321, 0, 45),
                                (1366, 0, 46),
                                (1412, 0, 46),
                                (1458, 0, 46),
                                (1504, 0, 46),
                                (1550, 0, 46),
                                (1596, 0, 46),
                                (1642, 0, 46),
                                (1688, 0, 46),
                                (1734, 0, 46),
                                (1780, 0, 20),
                                (1800, 0, 46),
                                (1846, 0, 20),
                                (1866, 0, 45),
                                (1911, 3, 16),
                                (1927, 3, 16),
                                (1943, 0, 20),
                                (1963, 3, 16),
                                (1979, 18, 1),
                                (1980, 0, 46),
                                (2026, 9, 37),
                                (2063, 0, 46),
                                (2109, 18, 1),
                                (2110, 9, 33),
                                (2143, 9, 10),
                                (2153, 9, 10),
                                (2163, 9, 33),
                                (2196, 9, 10),
                                (2206, 18, 1),
                                (2207, 9, 10),
                                (2217, 0, 46),
                                (2263, 18, 1),
                                (2264, 18, 1),
                                (2265, 18, 1),
                                (2266, 18, 1),
                                (2267, 0, 46),
                                (2313, 18, 1),
                                (2314, 0, 46),
                                (2360, 0, 46),
                                (2406, 3, 43),
                                (2449, 0, 46),
                                (2495, 3, 43),
                                (2538, 0, 46),
                                (2584, 0, 46),
                                (2630, 0, 46),
                                (2676, 0, 46),
                                (2722, 3, 43),
                                (2765, 31, 15),
                                (2780, 0, 46),
                                (2826, 0, 46),
                                (2872, 0, 46),
                                (2918, 0, 46),
                                (2964, 3, 43),
                                (3007, 3, 43),
                                (3050, 10, 36),
                                (3086, 3, 43),
                                (3129, 3, 43),
                                (3172, 3, 43),
                                (3215, 3, 43),
                                (3258, 3, 43),
                                (3301, 3, 43),
                                (3344, 3, 43),
                                (3387, 3, 43),
                                (3430, 3, 43),
                                (3473, 3, 43),
                                (3516, 0, 47),
                                (3563, 38, 1),
                                (3564, 0, 47),
                                (3611, 3, 43),
                                (3654, 0, 46),
                                (3700, 38, 1),
                                (3701, 0, 47),
                                (3748, 0, 46),
                                (3794, 38, 1),
                                (3795, 0, 47),
                                (3842, 0, 39),
                                (3881, 0, 39),
                                (3920, 0, 39),
                                (3959, 38, 1),
                                (3960, 0, 47),
                                (4007, 0, 46),
                                (4053, 38, 1),
                                (4054, 0, 47),
                                (4101, 38, 1),
                                (4102, 0, 47),
                                (4149, 0, 46),
                                (4195, 0, 45),
                                (4240, 0, 47),
                                (4287, 0, 45),
                                (4332, 0, 45),
                                (4377, 0, 45),
                                (4422, 38, 1),
                                (4423, 0, 47),
                                (4470, 38, 1),
                                (4471, 0, 47),
                                (4518, 0, 46),
                                (4564, 16, 30),
                                (4594, 38, 1),
                                (4595, 0, 47),
                                (4642, 38, 1),
                                (4643, 0, 47),
                                (4690, 0, 46),
                                (4736, 38, 1),
                                (4737, 0, 47),
                                (4784, 38, 1),
                                (4785, 0, 47),
                                (4832, 0, 45),
                                (4877, 0, 47),
                                (4924, 38, 1),
                                (4925, 0, 47),
                                (4972, 0, 45),
                                (5017, 0, 47),
                                (5064, 38, 1),
                                (5065, 0, 47),
                                (5112, 0, 45),
                                (5157, 0, 47),
                                (5204, 38, 1),
                                (5205, 0, 47),
                                (5252, 0, 45),
                                (5297, 0, 47),
                                (5344, 38, 1),
                                (5345, 0, 47),
                                (5392, 38, 8),
                                (5400, 0, 47),
                                (5447, 38, 1),
                                (5448, 0, 47),
                                (5495, 0, 46),
                                (5541, 38, 1),
                                (5542, 0, 47),
                                (5589, 38, 1),
                                (5590, 0, 47),
                                (5637, 0, 46),
                                (5683, 38, 1),
                                (5684, 0, 47),
                                (5731, 38, 1),
                                (5732, 0, 47),
                                (5779, 0, 45),
                                (5824, 0, 47),
                                (5871, 38, 1),
                                (5872, 0, 47),
                                (5919, 0, 46),
                                (5965, 17, 22),
                                (5987, 0, 46),
                                (6033, 18, 1),
                                (6034, 18, 1),
                                (6035, 18, 27),
                                (6062, 11, 1),
                                (6063, 18, 1),
                                (6064, 18, 27),
                                (6091, 13, 1),
                                (6092, 18, 1),
                                (6093, 0, 0),
                                (6093, 0, 47),
                                (6140, 18, 1),
                                (6141, 0, 0),
                                (6141, 0, 47),
                                (6188, 0, 47),
                                (6235, 38, 1),
                                (6236, 0, 47),
                                (6283, 0, 46),
                                (6329, 38, 1),
                                (6330, 0, 47),
                                (6377, 38, 1),
                                (6378, 0, 47),
                                (6425, 38, 1),
                                (6426, 0, 47),
                                (6473, 0, 47),
                                (6520, 0, 47),
                                (6567, 46, 1),
                                (6568, 46, 1),
                                (6569, 0, 0),
                            ],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 320usize];
                                values[0] = Some(ShiftTarget::new(210, true));
                                values[14] = Some(ShiftTarget::new(211, false));
                                values[15] = Some(ShiftTarget::new(211, true));
                                values[16] = Some(ShiftTarget::new(213, true));
                                values[35] = Some(ShiftTarget::new(213, false));
                                values[36] = Some(ShiftTarget::new(4, true));
                                values[37] = Some(ShiftTarget::new(83, true));
                                values[38] = Some(ShiftTarget::new(112, true));
                                values[40] = Some(ShiftTarget::new(86, true));
                                values[42] = Some(ShiftTarget::new(39, true));
                                values[43] = Some(ShiftTarget::new(87, true));
                                values[52] = Some(ShiftTarget::new(88, true));
                                values[53] = Some(ShiftTarget::new(90, true));
                                values[54] = Some(ShiftTarget::new(39, true));
                                values[55] = Some(ShiftTarget::new(82, true));
                                values[56] = Some(ShiftTarget::new(39, true));
                                values[57] = Some(ShiftTarget::new(40, true));
                                values[58] = Some(ShiftTarget::new(39, true));
                                values[59] = Some(ShiftTarget::new(44, true));
                                values[75] = Some(ShiftTarget::new(56, true));
                                values[76] = Some(ShiftTarget::new(58, true));
                                values[77] = Some(ShiftTarget::new(59, true));
                                values[78] = Some(ShiftTarget::new(62, true));
                                values[79] = Some(ShiftTarget::new(19, true));
                                values[80] = Some(ShiftTarget::new(34, true));
                                values[96] = Some(ShiftTarget::new(35, true));
                                values[97] = Some(ShiftTarget::new(37, true));
                                values[98] = Some(ShiftTarget::new(36, true));
                                values[99] = Some(ShiftTarget::new(39, true));
                                values[100] = Some(ShiftTarget::new(64, true));
                                values[101] = Some(ShiftTarget::new(39, true));
                                values[102] = Some(ShiftTarget::new(55, true));
                                values[103] = Some(ShiftTarget::new(39, true));
                                values[104] = Some(ShiftTarget::new(57, true));
                                values[105] = Some(ShiftTarget::new(39, true));
                                values[106] = Some(ShiftTarget::new(44, true));
                                values[122] = Some(ShiftTarget::new(56, true));
                                values[123] = Some(ShiftTarget::new(61, true));
                                values[124] = Some(ShiftTarget::new(78, true));
                                values[143] = Some(ShiftTarget::new(80, true));
                                values[144] = Some(ShiftTarget::new(73, true));
                                values[145] = Some(ShiftTarget::new(69, true));
                                values[146] = Some(ShiftTarget::new(71, true));
                                values[147] = Some(ShiftTarget::new(85, true));
                                values[149] = Some(ShiftTarget::new(86, true));
                                values[151] = Some(ShiftTarget::new(39, true));
                                values[152] = Some(ShiftTarget::new(87, true));
                                values[161] = Some(ShiftTarget::new(88, true));
                                values[162] = Some(ShiftTarget::new(90, true));
                                values[163] = Some(ShiftTarget::new(89, true));
                                values[165] = Some(ShiftTarget::new(39, true));
                                values[166] = Some(ShiftTarget::new(87, true));
                                values[167] = Some(ShiftTarget::new(102, true));
                                values[182] = Some(ShiftTarget::new(103, true));
                                values[183] = Some(ShiftTarget::new(105, true));
                                values[184] = Some(ShiftTarget::new(97, true));
                                values[185] = Some(ShiftTarget::new(104, true));
                                values[186] = Some(ShiftTarget::new(108, true));
                                values[187] = Some(ShiftTarget::new(119, true));
                                values[208] = Some(ShiftTarget::new(120, true));
                                values[209] = Some(ShiftTarget::new(122, true));
                                values[210] = Some(ShiftTarget::new(121, true));
                                values[211] = Some(ShiftTarget::new(119, true));
                                values[232] = Some(ShiftTarget::new(120, true));
                                values[233] = Some(ShiftTarget::new(127, true));
                                values[234] = Some(ShiftTarget::new(132, true));
                                values[235] = Some(ShiftTarget::new(133, true));
                                values[236] = Some(ShiftTarget::new(135, true));
                                values[237] = Some(ShiftTarget::new(134, true));
                                values[238] = Some(ShiftTarget::new(141, true));
                                values[239] = Some(ShiftTarget::new(132, true));
                                values[240] = Some(ShiftTarget::new(133, true));
                                values[241] = Some(ShiftTarget::new(152, true));
                                values[242] = Some(ShiftTarget::new(132, true));
                                values[243] = Some(ShiftTarget::new(133, true));
                                values[244] = Some(ShiftTarget::new(156, true));
                                values[245] = Some(ShiftTarget::new(132, true));
                                values[246] = Some(ShiftTarget::new(133, true));
                                values[247] = Some(ShiftTarget::new(160, true));
                                values[248] = Some(ShiftTarget::new(132, true));
                                values[249] = Some(ShiftTarget::new(133, true));
                                values[250] = Some(ShiftTarget::new(164, true));
                                values[251] = Some(ShiftTarget::new(119, true));
                                values[272] = Some(ShiftTarget::new(120, true));
                                values[273] = Some(ShiftTarget::new(173, true));
                                values[274] = Some(ShiftTarget::new(132, true));
                                values[275] = Some(ShiftTarget::new(133, true));
                                values[276] = Some(ShiftTarget::new(182, true));
                                values[277] = Some(ShiftTarget::new(197, true));
                                values[283] = Some(ShiftTarget::new(198, true));
                                values[284] = Some(ShiftTarget::new(210, true));
                                values[298] = Some(ShiftTarget::new(211, false));
                                values[299] = Some(ShiftTarget::new(211, true));
                                values[319] = Some(ShiftTarget::new(212, true));
                                values
                            },
                            spans: &[
                                (0, 0, 0),
                                (0, 0, 36),
                                (36, 1, 1),
                                (37, 0, 0),
                                (37, 0, 0),
                                (37, 2, 17),
                                (54, 0, 0),
                                (54, 7, 2),
                                (56, 0, 0),
                                (56, 0, 0),
                                (56, 0, 0),
                                (56, 7, 2),
                                (58, 0, 0),
                                (58, 0, 0),
                                (58, 0, 0),
                                (58, 0, 0),
                                (58, 7, 21),
                                (79, 21, 1),
                                (80, 0, 0),
                                (80, 6, 18),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 0, 0),
                                (98, 6, 1),
                                (99, 0, 0),
                                (99, 0, 0),
                                (99, 0, 0),
                                (99, 0, 0),
                                (99, 0, 0),
                                (99, 7, 2),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 0, 0),
                                (101, 7, 2),
                                (103, 0, 0),
                                (103, 7, 2),
                                (105, 0, 0),
                                (105, 0, 0),
                                (105, 0, 0),
                                (105, 7, 19),
                                (124, 0, 0),
                                (124, 0, 0),
                                (124, 0, 0),
                                (124, 9, 20),
                                (144, 10, 1),
                                (145, 0, 0),
                                (145, 29, 1),
                                (146, 0, 0),
                                (146, 0, 0),
                                (146, 29, 1),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 0, 0),
                                (147, 3, 16),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 0, 0),
                                (163, 5, 4),
                                (167, 0, 0),
                                (167, 4, 17),
                                (184, 0, 0),
                                (184, 12, 1),
                                (185, 0, 0),
                                (185, 0, 0),
                                (185, 0, 0),
                                (185, 0, 0),
                                (185, 0, 0),
                                (185, 0, 0),
                                (185, 0, 0),
                                (185, 0, 0),
                                (185, 0, 0),
                                (185, 0, 0),
                                (185, 4, 1),
                                (186, 0, 0),
                                (186, 11, 1),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 0, 0),
                                (187, 12, 23),
                                (210, 0, 0),
                                (210, 0, 0),
                                (210, 0, 0),
                                (210, 12, 1),
                                (211, 0, 0),
                                (211, 0, 0),
                                (211, 0, 0),
                                (211, 12, 23),
                                (234, 0, 0),
                                (234, 0, 0),
                                (234, 0, 0),
                                (234, 0, 0),
                                (234, 0, 0),
                                (234, 30, 3),
                                (237, 0, 0),
                                (237, 0, 0),
                                (237, 30, 1),
                                (238, 0, 0),
                                (238, 0, 0),
                                (238, 0, 0),
                                (238, 0, 0),
                                (238, 0, 0),
                                (238, 0, 0),
                                (238, 11, 1),
                                (239, 0, 0),
                                (239, 0, 0),
                                (239, 0, 0),
                                (239, 0, 0),
                                (239, 0, 0),
                                (239, 0, 0),
                                (239, 0, 0),
                                (239, 0, 0),
                                (239, 0, 0),
                                (239, 30, 3),
                                (242, 0, 0),
                                (242, 0, 0),
                                (242, 0, 0),
                                (242, 30, 3),
                                (245, 0, 0),
                                (245, 0, 0),
                                (245, 0, 0),
                                (245, 30, 3),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 30, 3),
                                (251, 0, 0),
                                (251, 0, 0),
                                (251, 0, 0),
                                (251, 0, 0),
                                (251, 0, 0),
                                (251, 0, 0),
                                (251, 0, 0),
                                (251, 12, 23),
                                (274, 0, 0),
                                (274, 0, 0),
                                (274, 0, 0),
                                (274, 0, 0),
                                (274, 0, 0),
                                (274, 0, 0),
                                (274, 0, 0),
                                (274, 0, 0),
                                (274, 0, 0),
                                (274, 30, 3),
                                (277, 0, 0),
                                (277, 0, 0),
                                (277, 0, 0),
                                (277, 0, 0),
                                (277, 0, 0),
                                (277, 7, 7),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 0),
                                (284, 0, 36),
                                (320, 0, 0),
                                (320, 0, 0),
                                (320, 0, 0),
                            ],
                            keys: &[],
                            ranks: None,
                        },
                        folds: &[],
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
