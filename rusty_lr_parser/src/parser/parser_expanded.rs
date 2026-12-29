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
# of states: 213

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
45: Pattern -> dollar ident lparen Pattern comma Pattern comma? rparen
46: Pattern -> dollar ident lparen Pattern comma Pattern comma plus question? rparen
47: Pattern -> dollar ident lparen Pattern comma Pattern comma star question? rparen
48: Pattern -> dollar ident lparen Pattern comma Pattern error rparen
49: Pattern -> dollar ident lparen Pattern comma Pattern comma error rparen
50: Action -> bracegroup
51: Action -> error
52: Action ->
53: IdentOrLiteral -> ident
54: IdentOrLiteral -> byte_literal
55: IdentOrLiteral -> char_literal
56: AllowTarget -> ident
57: AllowTarget -> dollar
58: AllowTarget -> byte_literal
59: AllowTarget -> char_literal
60: AllowTarget -> char_literal minus char_literal
61: AllowTarget -> byte_literal minus byte_literal
62: AllowTarget -> TerminalSet
63: Directive -> percent token ident [^semicolon]+ semicolon
64: Directive -> percent token ident semicolon
65: Directive -> percent token error semicolon
66: Directive -> percent merge ident Action semicolon
67: Directive -> percent merge error semicolon
68: Directive -> percent start ident semicolon
69: Directive -> percent start error semicolon
70: Directive -> percent tokentype [^semicolon]+ semicolon
71: Directive -> percent tokentype semicolon
72: Directive -> percent userdata [^semicolon]+ semicolon
73: Directive -> percent userdata semicolon
74: Directive -> percent left IdentOrLiteral+ semicolon
75: Directive -> percent left error semicolon
76: Directive -> percent right IdentOrLiteral+ semicolon
77: Directive -> percent right error semicolon
78: Directive -> percent precedence IdentOrLiteral+ semicolon
79: Directive -> percent precedence error semicolon
80: Directive -> percent errortype [^semicolon]+ semicolon
81: Directive -> percent errortype semicolon
82: Directive -> percent moduleprefix [^semicolon]+ semicolon
83: Directive -> percent moduleprefix semicolon
84: Directive -> percent lalr semicolon
85: Directive -> percent lalr error semicolon
86: Directive -> percent optimize ident semicolon
87: Directive -> percent optimize error semicolon
88: Directive -> percent location [^semicolon]+ semicolon
89: Directive -> percent location semicolon
90: Directive -> percent deny ident semicolon
91: Directive -> percent deny error semicolon
92: Directive -> percent allow ident semicolon
93: Directive -> percent allow ident lparen AllowTarget rparen semicolon
94: Directive -> percent allow ident lparen error rparen semicolon
95: Directive -> percent allow error semicolon
96: Directive -> percent ident semicolon
97: Directive -> percent error semicolon
98: GrammarLine -> Rule
99: GrammarLine -> Directive
100: Grammar -> GrammarLine+
101: MappedSymbol+ -> MappedSymbol
102: MappedSymbol+ -> MappedSymbol+ MappedSymbol
103: MappedSymbol* -> MappedSymbol+
104: MappedSymbol* ->
105: PrecDef+ -> PrecDef
106: PrecDef+ -> PrecDef+ PrecDef
107: PrecDef* -> PrecDef+
108: PrecDef* ->
109: caret? -> caret
110: caret? ->
111: TerminalSetItem+ -> TerminalSetItem
112: TerminalSetItem+ -> TerminalSetItem+ TerminalSetItem
113: TerminalSetItem* -> TerminalSetItem+
114: TerminalSetItem* ->
115: Pattern+ -> Pattern
116: Pattern+ -> Pattern+ Pattern
117: Pattern* -> Pattern+
118: Pattern* ->
119: $sep(Pattern*, pipe, +) -> Pattern*
120: $sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +) pipe Pattern*
121: $sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +)
122: comma? -> comma
123: comma? ->
124: question? -> question
125: question? ->
126: [^semicolon] -> ident
127: [^semicolon] -> colon
128: [^semicolon] -> pipe
129: [^semicolon] -> percent
130: [^semicolon] -> equal
131: [^semicolon] -> plus
132: [^semicolon] -> star
133: [^semicolon] -> question
134: [^semicolon] -> caret
135: [^semicolon] -> minus
136: [^semicolon] -> exclamation
137: [^semicolon] -> dot
138: [^semicolon] -> dollar
139: [^semicolon] -> comma
140: [^semicolon] -> int_literal
141: [^semicolon] -> byte_literal
142: [^semicolon] -> byte_str_literal
143: [^semicolon] -> char_literal
144: [^semicolon] -> str_literal
145: [^semicolon] -> [other_literal, <Others>]
146: [^semicolon] -> parengroup
147: [^semicolon] -> bracegroup
148: [^semicolon] -> bounds
149: [^semicolon] -> lparen
150: [^semicolon] -> rparen
151: [^semicolon] -> lbracket
152: [^semicolon] -> rbracket
153: [^semicolon] -> left
154: [^semicolon] -> right
155: [^semicolon] -> token
156: [^semicolon] -> merge
157: [^semicolon] -> start
158: [^semicolon] -> tokentype
159: [^semicolon] -> userdata
160: [^semicolon] -> errortype
161: [^semicolon] -> moduleprefix
162: [^semicolon] -> lalr
163: [^semicolon] -> prec
164: [^semicolon] -> precedence
165: [^semicolon] -> optimize
166: [^semicolon] -> dprec
167: [^semicolon] -> location
168: [^semicolon] -> allow
169: [^semicolon] -> deny
170: [^semicolon]+ -> [^semicolon]
171: [^semicolon]+ -> [^semicolon]+ [^semicolon]
172: [^semicolon]+ -> [^semicolon]+
173: IdentOrLiteral+ -> IdentOrLiteral
174: IdentOrLiteral+ -> IdentOrLiteral+ IdentOrLiteral
175: IdentOrLiteral+ -> IdentOrLiteral+
176: GrammarLine+ -> GrammarLine
177: GrammarLine+ -> GrammarLine GrammarLine+
178: Augmented -> VirtualStart(0) Grammar eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr_core::__prelude::*;
///Parse `Grammar` with `GrammarContext::new(data)` for `Global` or `GrammarContext::new_in(data, allocator)` for an explicit allocator. Use `try_new` or `try_new_in` to handle allocation failures during construction. See [`ParseError`] and [`GrammarDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type GrammarContext<__RustyLRAllocator = ::rusty_lr_core::__prelude::Global> =
    GrammarDfsContext<__RustyLRAllocator>;
#[allow(non_camel_case_types, dead_code)]
/// Depth-first parsing context. The allocator can be a borrowed handle.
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
/// Error returned by parsing, including when using the default `Global` allocator.
///
/// Match `Failure::Syntax(error)` for [`SyntaxError`] diagnostics and
/// `Failure::Allocation(_)` if the search ran out of storage. Reset
/// the context before starting another parse. After `parse_all`
/// returns an iterator, check each item for a late allocation failure.
pub type ParseError<__RustyLRAllocator = ::rusty_lr_core::__prelude::Global> =
    ::rusty_lr_core::parser::Failure<SyntaxError<__RustyLRAllocator>>;
#[allow(unused_imports)]
use ::rusty_lr_core::parser::allocation::PushValue as _;
#[allow(dead_code)]
/// Input position and branch diagnostics carried by `Failure::Syntax`.
/// Its branch storage uses the same allocator as the context.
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
            Lexed::Pipe(_) => TerminalClasses::pipe,
            Lexed::Percent(_) => TerminalClasses::percent,
            Lexed::Equal(_) => TerminalClasses::equal,
            Lexed::Caret(_) => TerminalClasses::caret,
            Lexed::Dot(_) => TerminalClasses::dot,
            Lexed::Dollar(_) => TerminalClasses::dollar,
            Lexed::Comma(_) => TerminalClasses::comma,
            Lexed::IntLiteral(_) => TerminalClasses::int_literal,
            Lexed::ByteLiteral(_) => TerminalClasses::byte_literal,
            Lexed::ByteStrLiteral(_) => TerminalClasses::byte_str_literal,
            Lexed::CharLiteral(_) => TerminalClasses::char_literal,
            Lexed::StrLiteral(_) => TerminalClasses::str_literal,
            Lexed::ParenGroup(parengroup) => TerminalClasses::parengroup,
            Lexed::BraceGroup(bracegroup) => TerminalClasses::bracegroup,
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
            Lexed::Semicolon(_) => TerminalClasses::semicolon,
            Lexed::Plus(_) => TerminalClasses::plus,
            Lexed::Star(_) => TerminalClasses::star,
            Lexed::Question(_) => TerminalClasses::question,
            Lexed::Exclamation(_) => TerminalClasses::exclamation,
            Lexed::Bounds(_, _) => TerminalClasses::bounds,
            Lexed::Minus(_) => TerminalClasses::minus,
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
    Action,
    IdentOrLiteral,
    AllowTarget,
    Directive,
    GrammarLine,
    Grammar,
    _MappedSymbolPlusInner16,
    _MappedSymbolStar17,
    _PrecDefPlusInner18,
    _PrecDefStar19,
    _caretQuestion20,
    _TerminalSetItemPlusInner21,
    _TerminalSetItemStar22,
    _PatternPlusInner23,
    _PatternStar24,
    __PatternStar24SepPlusInner25,
    __PatternStar24SepPlus26,
    _commaQuestion27,
    _questionQuestion28,
    _TermSet29,
    __TermSet29PlusInner30,
    __TermSet29Plus31,
    _IdentOrLiteralPlusInner32,
    _IdentOrLiteralPlus33,
    _GrammarLinePlus34,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 35usize, "Non-terminal index out of bounds");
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
            NonTerminals::Action => "Action",
            NonTerminals::IdentOrLiteral => "IdentOrLiteral",
            NonTerminals::AllowTarget => "AllowTarget",
            NonTerminals::Directive => "Directive",
            NonTerminals::GrammarLine => "GrammarLine",
            NonTerminals::Grammar => "Grammar",
            NonTerminals::_MappedSymbolPlusInner16 => "MappedSymbol+",
            NonTerminals::_MappedSymbolStar17 => "MappedSymbol*",
            NonTerminals::_PrecDefPlusInner18 => "PrecDef+",
            NonTerminals::_PrecDefStar19 => "PrecDef*",
            NonTerminals::_caretQuestion20 => "caret?",
            NonTerminals::_TerminalSetItemPlusInner21 => "TerminalSetItem+",
            NonTerminals::_TerminalSetItemStar22 => "TerminalSetItem*",
            NonTerminals::_PatternPlusInner23 => "Pattern+",
            NonTerminals::_PatternStar24 => "Pattern*",
            NonTerminals::__PatternStar24SepPlusInner25 => "$sep(Pattern*, pipe, +)",
            NonTerminals::__PatternStar24SepPlus26 => "$sep(Pattern*, pipe, +)",
            NonTerminals::_commaQuestion27 => "comma?",
            NonTerminals::_questionQuestion28 => "question?",
            NonTerminals::_TermSet29 => "[^semicolon]",
            NonTerminals::__TermSet29PlusInner30 => "[^semicolon]+",
            NonTerminals::__TermSet29Plus31 => "[^semicolon]+",
            NonTerminals::_IdentOrLiteralPlusInner32 => "IdentOrLiteral+",
            NonTerminals::_IdentOrLiteralPlus33 => "IdentOrLiteral+",
            NonTerminals::_GrammarLinePlus34 => "GrammarLine+",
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
            NonTerminals::Action => None,
            NonTerminals::IdentOrLiteral => None,
            NonTerminals::AllowTarget => None,
            NonTerminals::Directive => None,
            NonTerminals::GrammarLine => None,
            NonTerminals::Grammar => None,
            NonTerminals::_MappedSymbolPlusInner16 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_MappedSymbolStar17 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_PrecDefPlusInner18 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_PrecDefStar19 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_caretQuestion20 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_TerminalSetItemPlusInner21 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TerminalSetItemStar22 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_PatternPlusInner23 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_PatternStar24 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::__PatternStar24SepPlusInner25 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__PatternStar24SepPlus26 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_commaQuestion27 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_questionQuestion28 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_TermSet29 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::__TermSet29PlusInner30 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__TermSet29Plus31 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_IdentOrLiteralPlusInner32 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_IdentOrLiteralPlus33 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_GrammarLinePlus34 => {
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
    ) -> IdentOrLiteral {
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
    ) -> AllowTarget {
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
    ) -> Vec<(Option<Located<String>>, PatternArgs), __RustyLRAllocator> {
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
    ) -> Vec<PrecDPrecArgs, __RustyLRAllocator> {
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
    ) -> Option<Lexed> {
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
    ) -> Vec<TerminalSetItem, __RustyLRAllocator> {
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
    ) -> Vec<PatternArgs, __RustyLRAllocator> {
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
    ) -> Vec<Vec<PatternArgs, __RustyLRAllocator>, __RustyLRAllocator> {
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
    ) -> Vec<Lexed, __RustyLRAllocator> {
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
    ) -> Vec<IdentOrLiteral, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant19(value) = slot else { unreachable!() };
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
                __Data:: < __RustyLRAllocator > ::__variant13(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant12(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut Action = Self::__take__variant2::<false>(__data_stack);
        let mut PrecDef = Self::__take__variant13::<false>(__data_stack);
        let mut MappedSymbol = Self::__take__variant12::<true>(__data_stack);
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
                __Data:: < __RustyLRAllocator > ::__variant10(_)))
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
        let mut IdentOrLiteral = Self::__take__variant10::<false>(__data_stack);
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
                __Data:: < __RustyLRAllocator > ::__variant15(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant14(_)))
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
        let mut TerminalSetItem = Self::__take__variant15::<false>(__data_stack);
        let mut caret = Self::__take__variant14::<false>(__data_stack);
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
                __Data:: < __RustyLRAllocator > ::__variant14(_)))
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
        let mut caret = Self::__take__variant14::<false>(__data_stack);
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
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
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
        let mut Pattern = Self::__take__variant17::<false>(__data_stack);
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
    ///Pattern -> dollar ident lparen Pattern comma Pattern comma? rparen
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
        __data_stack.truncate(__data_stack.len() - 2);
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
                PatternArgs::Sep {
                    base: Box::new(base),
                    delimiter: Box::new(del),
                    at_least_one: false,
                    lazy: false,
                    location: *__rustylr_location0,
                }
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant9(__res))?;
        Ok(())
    }
    ///Pattern -> dollar ident lparen Pattern comma Pattern comma plus question? rparen
    #[inline]
    fn reduce_Pattern_19(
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
                __Data:: < __RustyLRAllocator > ::__variant14(_)))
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
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 9usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 8);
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
        let mut question = Self::__take__variant14::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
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
                PatternArgs::Sep {
                    base: Box::new(base),
                    delimiter: Box::new(del),
                    at_least_one: true,
                    lazy: question.is_some(),
                    location: *__rustylr_location0,
                }
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant9(__res))?;
        Ok(())
    }
    ///Pattern -> dollar ident lparen Pattern comma Pattern comma star question? rparen
    #[inline]
    fn reduce_Pattern_20(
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
                __Data:: < __RustyLRAllocator > ::__variant14(_)))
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
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 9usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 8);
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
        let mut question = Self::__take__variant14::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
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
                PatternArgs::Sep {
                    base: Box::new(base),
                    delimiter: Box::new(del),
                    at_least_one: false,
                    lazy: question.is_some(),
                    location: *__rustylr_location0,
                }
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant9(__res))?;
        Ok(())
    }
    ///Pattern -> dollar ident lparen Pattern comma Pattern error rparen
    #[inline]
    fn reduce_Pattern_21(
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
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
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
                data.error_recovered
                    .push(RecoveredError {
                        message: "Unexpected $sep arguments".to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                PatternArgs::Sep {
                    base: Box::new(base),
                    delimiter: Box::new(del),
                    at_least_one: false,
                    lazy: false,
                    location: *__rustylr_location0,
                }
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant9(__res))?;
        Ok(())
    }
    ///Pattern -> dollar ident lparen Pattern comma Pattern comma error rparen
    #[inline]
    fn reduce_Pattern_22(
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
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
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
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
                data.error_recovered
                    .push(RecoveredError {
                        message: "Expected '+', '+?', '*', or '*?' repetition"
                            .to_string(),
                        link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                            .to_string(),
                        location: __rustylr_location_error,
                    });
                PatternArgs::Sep {
                    base: Box::new(base),
                    delimiter: Box::new(del),
                    at_least_one: false,
                    lazy: false,
                    location: *__rustylr_location0,
                }
            })
        })()
            .map_err(::rusty_lr_core::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant9(__res))?;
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
        *__data_stack.last_mut().unwrap() = Self::__variant10(__res);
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
        *__data_stack.last_mut().unwrap() = Self::__variant10(__res);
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
        *__data_stack.last_mut().unwrap() = Self::__variant10(__res);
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
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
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
        __data_stack.push_value(Self::__variant11(__res))?;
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
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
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
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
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
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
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
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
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
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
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
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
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
        let mut __rustylr_data_3 = Self::__take__variant18::<false>(__data_stack);
        let mut ident = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_3 = Self::custom_reduce_action_0(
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
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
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
        let mut __rustylr_data_2 = Self::__take__variant18::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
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
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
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
        let mut __rustylr_data_2 = Self::__take__variant18::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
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
                __Data:: < __RustyLRAllocator > ::__variant19(_)))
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
        let mut IdentOrLiteral = Self::__take__variant19::<false>(__data_stack);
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
                __Data:: < __RustyLRAllocator > ::__variant19(_)))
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
        let mut IdentOrLiteral = Self::__take__variant19::<false>(__data_stack);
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
                __Data:: < __RustyLRAllocator > ::__variant19(_)))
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
        let mut IdentOrLiteral = Self::__take__variant19::<false>(__data_stack);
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
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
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
        let mut __rustylr_data_2 = Self::__take__variant18::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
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
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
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
        let mut __rustylr_data_2 = Self::__take__variant18::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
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
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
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
        let mut __rustylr_data_2 = Self::__take__variant18::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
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
                __Data:: < __RustyLRAllocator > ::__variant11(_)))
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
        let mut AllowTarget = Self::__take__variant11::<false>(__data_stack);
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
    fn reduce__MappedSymbolPlusInner16_0(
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
        *__data_stack.last_mut().unwrap() = Self::__variant12(__res);
        Ok(())
    }
    ///MappedSymbol+ -> MappedSymbol+ MappedSymbol
    #[inline]
    fn reduce__MappedSymbolPlusInner16_1(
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
                __Data:: < __RustyLRAllocator > ::__variant12(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant6::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant12(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///MappedSymbol* ->
    #[inline]
    fn reduce__MappedSymbolStar17_1(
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
        __data_stack.push_value(Self::__variant12(__res))?;
        Ok(())
    }
    ///PrecDef+ -> PrecDef
    #[inline]
    fn reduce__PrecDefPlusInner18_0(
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
        *__data_stack.last_mut().unwrap() = Self::__variant13(__res);
        Ok(())
    }
    ///PrecDef+ -> PrecDef+ PrecDef
    #[inline]
    fn reduce__PrecDefPlusInner18_1(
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
                __Data:: < __RustyLRAllocator > ::__variant13(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant5::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant13(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///PrecDef* ->
    #[inline]
    fn reduce__PrecDefStar19_1(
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
        __data_stack.push_value(Self::__variant13(__res))?;
        Ok(())
    }
    ///caret? -> caret
    #[inline]
    fn reduce__caretQuestion20_0(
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
        *__data_stack.last_mut().unwrap() = Self::__variant14(__res);
        Ok(())
    }
    ///caret? ->
    #[inline]
    fn reduce__caretQuestion20_1(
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
        __data_stack.push_value(Self::__variant14(__res))?;
        Ok(())
    }
    ///TerminalSetItem+ -> TerminalSetItem
    #[inline]
    fn reduce__TerminalSetItemPlusInner21_0(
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
        *__data_stack.last_mut().unwrap() = Self::__variant15(__res);
        Ok(())
    }
    ///TerminalSetItem+ -> TerminalSetItem+ TerminalSetItem
    #[inline]
    fn reduce__TerminalSetItemPlusInner21_1(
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
                __Data:: < __RustyLRAllocator > ::__variant15(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant7::<false>(__data_stack);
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
    ///TerminalSetItem* ->
    #[inline]
    fn reduce__TerminalSetItemStar22_1(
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
    ///Pattern+ -> Pattern
    #[inline]
    fn reduce__PatternPlusInner23_0(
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
        *__data_stack.last_mut().unwrap() = Self::__variant16(__res);
        Ok(())
    }
    ///Pattern+ -> Pattern+ Pattern
    #[inline]
    fn reduce__PatternPlusInner23_1(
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
                __Data:: < __RustyLRAllocator > ::__variant16(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant9::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant16(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Pattern* ->
    #[inline]
    fn reduce__PatternStar24_1(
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
        __data_stack.push_value(Self::__variant16(__res))?;
        Ok(())
    }
    ///$sep(Pattern*, pipe, +) -> Pattern*
    #[inline]
    fn reduce___PatternStar24SepPlusInner25_0(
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
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant16::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            ::rusty_lr_core::parser::allocation::start_list(
                __first,
                __rustylr_allocator,
            )?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant17(__res);
        Ok(())
    }
    ///$sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +) pipe Pattern*
    #[inline]
    fn reduce___PatternStar24SepPlusInner25_1(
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant17(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant16::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant17(__rustylr_items) => __rustylr_items.push_value(__token1)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///question? -> question
    #[inline]
    fn reduce__questionQuestion28_0(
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
        *__data_stack.last_mut().unwrap() = Self::__variant14(__res);
        Ok(())
    }
    ///question? ->
    #[inline]
    fn reduce__questionQuestion28_1(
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
        __data_stack.push_value(Self::__variant14(__res))?;
        Ok(())
    }
    ///[^semicolon]+ -> [^semicolon]
    #[inline]
    fn reduce___TermSet29PlusInner30_0(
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
        *__data_stack.last_mut().unwrap() = Self::__variant18(__res);
        Ok(())
    }
    ///[^semicolon]+ -> [^semicolon]+ [^semicolon]
    #[inline]
    fn reduce___TermSet29PlusInner30_1(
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
                __Data:: < __RustyLRAllocator > ::__variant18(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__terminals::<false>(__data_stack);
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
    ///IdentOrLiteral+ -> IdentOrLiteral
    #[inline]
    fn reduce__IdentOrLiteralPlusInner32_0(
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
                __Data:: < __RustyLRAllocator > ::__variant10(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant10::<true>(__data_stack);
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
    ///IdentOrLiteral+ -> IdentOrLiteral+ IdentOrLiteral
    #[inline]
    fn reduce__IdentOrLiteralPlusInner32_1(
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
                __Data:: < __RustyLRAllocator > ::__variant10(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant19(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant10::<false>(__data_stack);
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
                    Self::__variant10(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant11(__value) => {
                    Self::__variant11(
                        (&::rusty_lr_core::parser::allocation::Leaf(__value))
                            .copy_value()?,
                    )
                }
                Self::__variant12(__value) => {
                    Self::__variant12(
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
                Self::__variant13(__value) => {
                    Self::__variant13(
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant14(__value) => {
                    Self::__variant14(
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
                        ::rusty_lr_core::parser::allocation::copy_list(
                            __value,
                            |__item| Ok(
                                (&::rusty_lr_core::parser::allocation::Leaf(__item))
                                    .copy_value()?,
                            ),
                        )?,
                    )
                }
                Self::__variant17(__value) => {
                    Self::__variant17(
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
                Self::reduce_Pattern_19(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            47usize => {
                Self::reduce_Pattern_20(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            48usize => {
                Self::reduce_Pattern_21(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            49usize => {
                Self::reduce_Pattern_22(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            50usize => {
                Self::reduce_Action_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            51usize => {
                Self::reduce_Action_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce_Action_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            53usize => {
                Self::reduce_IdentOrLiteral_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            54usize => {
                Self::reduce_IdentOrLiteral_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            55usize => {
                Self::reduce_IdentOrLiteral_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce_AllowTarget_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            57usize => {
                Self::reduce_AllowTarget_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            58usize => {
                Self::reduce_AllowTarget_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            59usize => {
                Self::reduce_AllowTarget_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            60usize => {
                Self::reduce_AllowTarget_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            61usize => {
                Self::reduce_AllowTarget_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            62usize => {
                Self::reduce_AllowTarget_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            63usize => {
                Self::reduce_Directive_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            64usize => {
                Self::reduce_Directive_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            65usize => {
                Self::reduce_Directive_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            66usize => {
                Self::reduce_Directive_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            67usize => {
                Self::reduce_Directive_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            68usize => {
                Self::reduce_Directive_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            69usize => {
                Self::reduce_Directive_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            70usize => {
                Self::reduce_Directive_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            71usize => {
                Self::reduce_Directive_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            72usize => {
                Self::reduce_Directive_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            73usize => {
                Self::reduce_Directive_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            74usize => {
                Self::reduce_Directive_11(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            75usize => {
                Self::reduce_Directive_12(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            76usize => {
                Self::reduce_Directive_13(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            77usize => {
                Self::reduce_Directive_14(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            78usize => {
                Self::reduce_Directive_15(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            79usize => {
                Self::reduce_Directive_16(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            80usize => {
                Self::reduce_Directive_17(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            81usize => {
                Self::reduce_Directive_18(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            82usize => {
                Self::reduce_Directive_19(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            83usize => {
                Self::reduce_Directive_20(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            84usize => {
                Self::reduce_Directive_21(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            85usize => {
                Self::reduce_Directive_22(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            86usize => {
                Self::reduce_Directive_23(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            87usize => {
                Self::reduce_Directive_24(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            88usize => {
                Self::reduce_Directive_25(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            89usize => {
                Self::reduce_Directive_26(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            90usize => {
                Self::reduce_Directive_27(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            91usize => {
                Self::reduce_Directive_28(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            92usize => {
                Self::reduce_Directive_29(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            93usize => {
                Self::reduce_Directive_30(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            94usize => {
                Self::reduce_Directive_31(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            95usize => {
                Self::reduce_Directive_32(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            96usize => {
                Self::reduce_Directive_33(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            97usize => {
                Self::reduce_Directive_34(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            98usize => {
                Self::reduce_GrammarLine_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            101usize => {
                Self::reduce__MappedSymbolPlusInner16_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            102usize => {
                Self::reduce__MappedSymbolPlusInner16_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            104usize => {
                Self::reduce__MappedSymbolStar17_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            105usize => {
                Self::reduce__PrecDefPlusInner18_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            106usize => {
                Self::reduce__PrecDefPlusInner18_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            108usize => {
                Self::reduce__PrecDefStar19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce__caretQuestion20_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce__caretQuestion20_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            111usize => {
                Self::reduce__TerminalSetItemPlusInner21_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            112usize => {
                Self::reduce__TerminalSetItemPlusInner21_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            114usize => {
                Self::reduce__TerminalSetItemStar22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            115usize => {
                Self::reduce__PatternPlusInner23_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            116usize => {
                Self::reduce__PatternPlusInner23_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            118usize => {
                Self::reduce__PatternStar24_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            119usize => {
                Self::reduce___PatternStar24SepPlusInner25_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            120usize => {
                Self::reduce___PatternStar24SepPlusInner25_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            124usize => {
                Self::reduce__questionQuestion28_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            125usize => {
                Self::reduce__questionQuestion28_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            170usize => {
                Self::reduce___TermSet29PlusInner30_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            171usize => {
                Self::reduce___TermSet29PlusInner30_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            173usize => {
                Self::reduce__IdentOrLiteralPlusInner32_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            174usize => {
                Self::reduce__IdentOrLiteralPlusInner32_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            103usize | 107usize | 113usize | 117usize | 121usize | 172usize
            | 175usize => {
                if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            123usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            122usize | 176usize => {
                if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            177usize => {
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
            7, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 9, 9,
            9, 10, 10, 10, 11, 11, 11, 11, 11, 11, 11, 12, 12, 12, 12, 12, 12, 12, 12,
            12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
            12, 12, 12, 12, 12, 12, 12, 12, 13, 13, 14, 15, 15, 16, 16, 17, 17, 18, 18,
            19, 19, 20, 20, 21, 21, 22, 22, 23, 23, 24, 24, 25, 26, 26, 27, 27, 28, 28,
            28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28,
            28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28,
            28, 28, 28, 28, 29, 29, 30, 31, 31, 32, 33, 33, 34,
        ],
        rule_lengths: &[
            5, 6, 1, 0, 3, 1, 3, 3, 3, 3, 3, 2, 1, 3, 3, 1, 3, 3, 1, 3, 3, 1, 3, 3, 4, 4,
            1, 1, 2, 3, 2, 3, 2, 3, 2, 3, 2, 1, 3, 3, 1, 1, 1, 1, 3, 8, 10, 10, 8, 9, 1,
            1, 0, 1, 1, 1, 1, 1, 1, 1, 3, 3, 1, 5, 4, 4, 5, 4, 4, 4, 4, 3, 4, 3, 4, 4, 4,
            4, 4, 4, 4, 3, 4, 3, 3, 4, 4, 4, 4, 3, 4, 4, 4, 7, 7, 4, 3, 3, 1, 1, 1, 1, 2,
            1, 0, 1, 2, 1, 0, 1, 0, 1, 2, 1, 0, 1, 2, 1, 0, 1, 3, 1, 1, 0, 1, 0, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 2, 1, 1, 2, 3,
        ],
        shift_term_data: &[
            2147516463, 2147549184, 3637252, 2147581967, 163842, 2147680256, 294919,
            327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075,
            229381, 2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413,
            2147975182, 524305, 557075, 2150072365, 2147745792, 294919, 327688,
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
            2149941293, 2162727, 2293800, 2149875757, 2149679145, 2261010, 2149679145,
            2359314, 2424850, 2490386, 2555922, 2148958247, 1540136, 1605673, 1671210,
            2149187627, 1769516, 2686979, 3506214, 2151022637, 2147680256, 294919,
            327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075,
            2148958247, 1540136, 1605673, 1671210, 2149187627, 1769516, 2147680256,
            294919, 327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305,
            557075, 2916356, 2949151, 3145762, 2150727725, 2150465536, 2150498315,
            2150531085, 2150563885, 2150662154, 2150694957, 2916356, 2150891536,
            2150924333, 3571750, 2151153664, 3735573, 3997718, 4161559, 4489240, 4685849,
            4849690, 4980763, 5111836, 5242909, 2152857630, 5505056, 5668897, 2153316387,
            5963812, 6586405, 2154233901, 3702822, 2150465536, 2150498315, 2150531085,
            2151252013, 3801126, 2150465536, 2150498315, 2150531085, 3964966, 2150465536,
            2150498315, 2150531085, 2151514157, 4063270, 4128806, 2151677952, 2151907373,
            2151743488, 2151743489, 2151743490, 2151743491, 2151743492, 2151743493,
            2151743494, 2151743495, 2151743496, 2151743497, 2151743498, 2151743499,
            2151743500, 2151743501, 2151743502, 2151743503, 2151743504, 2151743505,
            2151743506, 2151743507, 2151743508, 2151743509, 2151743510, 2151743511,
            2151743512, 2151743513, 2151743514, 2151743515, 2151743516, 2151743517,
            2151743518, 2151743519, 2151743520, 2151743521, 2151743522, 2151743523,
            2151743524, 2151743525, 4227110, 2151743527, 2151743528, 2151743529,
            2151743530, 2151743531, 2151743532, 2151809024, 2151809025, 2151809026,
            2151809027, 2151809028, 2151809029, 2151809030, 2151809031, 2151809032,
            2151809033, 2151809034, 2151809035, 2151809036, 2151809037, 2151809038,
            2151809039, 2151809040, 2151809041, 2151809042, 2151809043, 2151809044,
            2151809045, 2151809046, 2151809047, 2151809048, 2151809049, 2151809050,
            2151809051, 2151809052, 2151809053, 2151809054, 2151809055, 2151809056,
            2151809057, 2151809058, 2151809059, 2151809060, 2151809061, 2151809063,
            2151809064, 2151809065, 2151809066, 2151809067, 2151809068, 4390950, 4456486,
            2152005632, 2152103981, 2150891536, 2150924333, 4587558, 4653094, 2152202240,
            2152267821, 4751398, 4816934, 2151743488, 2151743489, 2151743490, 2151743491,
            2151743492, 2151743493, 2151743494, 2151743495, 2151743496, 2151743497,
            2151743498, 2151743499, 2151743500, 2151743501, 2151743502, 2151743503,
            2151743504, 2151743505, 2151743506, 2151743507, 2151743508, 2151743509,
            2151743510, 2151743511, 2151743512, 2151743513, 2151743514, 2151743515,
            2151743516, 2151743517, 2151743518, 2151743519, 2151743520, 2151743521,
            2151743522, 2151743523, 2151743524, 2151743525, 4882470, 2151743527,
            2151743528, 2151743529, 2151743530, 2151743531, 2151743532, 4948006,
            2151743488, 2151743489, 2151743490, 2151743491, 2151743492, 2151743493,
            2151743494, 2151743495, 2151743496, 2151743497, 2151743498, 2151743499,
            2151743500, 2151743501, 2151743502, 2151743503, 2151743504, 2151743505,
            2151743506, 2151743507, 2151743508, 2151743509, 2151743510, 2151743511,
            2151743512, 2151743513, 2151743514, 2151743515, 2151743516, 2151743517,
            2151743518, 2151743519, 2151743520, 2151743521, 2151743522, 2151743523,
            2151743524, 2151743525, 5013542, 2151743527, 2151743528, 2151743529,
            2151743530, 2151743531, 2151743532, 5079078, 2151743488, 2151743489,
            2151743490, 2151743491, 2151743492, 2151743493, 2151743494, 2151743495,
            2151743496, 2151743497, 2151743498, 2151743499, 2151743500, 2151743501,
            2151743502, 2151743503, 2151743504, 2151743505, 2151743506, 2151743507,
            2151743508, 2151743509, 2151743510, 2151743511, 2151743512, 2151743513,
            2151743514, 2151743515, 2151743516, 2151743517, 2151743518, 2151743519,
            2151743520, 2151743521, 2151743522, 2151743523, 2151743524, 2151743525,
            5144614, 2151743527, 2151743528, 2151743529, 2151743530, 2151743531,
            2151743532, 5210150, 2151743488, 2151743489, 2151743490, 2151743491,
            2151743492, 2151743493, 2151743494, 2151743495, 2151743496, 2151743497,
            2151743498, 2151743499, 2151743500, 2151743501, 2151743502, 2151743503,
            2151743504, 2151743505, 2151743506, 2151743507, 2151743508, 2151743509,
            2151743510, 2151743511, 2151743512, 2151743513, 2151743514, 2151743515,
            2151743516, 2151743517, 2151743518, 2151743519, 2151743520, 2151743521,
            2151743522, 2151743523, 2151743524, 2151743525, 5275686, 2151743527,
            2151743528, 2151743529, 2151743530, 2151743531, 2151743532, 5341222, 5406758,
            2152923181, 5472294, 2150465536, 2150498315, 2150531085, 2153021485, 5570598,
            5636134, 2153185280, 2153250861, 5734438, 5799974, 2151743488, 2151743489,
            2151743490, 2151743491, 2151743492, 2151743493, 2151743494, 2151743495,
            2151743496, 2151743497, 2151743498, 2151743499, 2151743500, 2151743501,
            2151743502, 2151743503, 2151743504, 2151743505, 2151743506, 2151743507,
            2151743508, 2151743509, 2151743510, 2151743511, 2151743512, 2151743513,
            2151743514, 2151743515, 2151743516, 2151743517, 2151743518, 2151743519,
            2151743520, 2151743521, 2151743522, 2151743523, 2151743524, 2151743525,
            5865510, 2151743527, 2151743528, 2151743529, 2151743530, 2151743531,
            2151743532, 5931046, 2153480192, 2154004525, 6029329, 6488102, 2153545728,
            294919, 6094856, 2153611275, 2153709581, 557075, 2153807917, 6160428,
            2153676811, 6258732, 2153775117, 6553638, 2154102784, 2154168365, 6651942,
            6717478, 6783014, 2147549184, 3637252, 2154430510,
        ],
        shift_term_offsets: &[
            0, 1, 3, 4, 4, 5, 14, 15, 25, 25, 25, 25, 34, 34, 34, 34, 34, 44, 45, 45, 49,
            50, 52, 52, 52, 53, 55, 55, 55, 56, 58, 58, 58, 59, 59, 59, 62, 62, 63, 63,
            63, 70, 79, 80, 80, 86, 87, 87, 88, 88, 89, 89, 89, 90, 90, 99, 104, 113,
            119, 119, 120, 129, 129, 130, 130, 138, 141, 142, 142, 143, 143, 144, 145,
            145, 146, 146, 147, 147, 148, 148, 148, 154, 157, 166, 166, 166, 172, 181,
            181, 182, 185, 189, 189, 189, 189, 189, 189, 191, 191, 191, 191, 191, 192,
            192, 194, 194, 194, 194, 194, 195, 195, 195, 212, 213, 213, 217, 218, 218,
            218, 221, 221, 222, 222, 226, 227, 227, 228, 228, 230, 275, 275, 275, 319,
            319, 320, 320, 321, 321, 323, 325, 326, 326, 327, 327, 329, 330, 330, 331,
            331, 376, 376, 377, 377, 422, 422, 423, 423, 468, 468, 469, 469, 514, 514,
            515, 515, 517, 517, 518, 518, 522, 523, 523, 524, 524, 526, 527, 527, 528,
            528, 573, 573, 574, 574, 576, 578, 585, 585, 585, 586, 587, 587, 588, 589,
            589, 589, 589, 589, 589, 589, 589, 590, 590, 592, 593, 593, 594, 594, 595,
            595, 595, 597, 597, 598, 598,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2154299392, 6848524, 2154332173, 2154397710, 6914081, 2147614721, 2150137858,
            2151088131, 2150236165, 2148761607, 2150268936, 2150301711, 2150367248,
            2148761607, 2150105096, 2148761607, 2148794376, 2148761607, 2148925448,
            2149318678, 2149384215, 2149416984, 2149515289, 2148106259, 2148597766,
            2148630548, 2148696085, 2148663302, 2148761607, 2149580808, 2148761607,
            2149285896, 2148761607, 2149351432, 2148761607, 2148925448, 2149318678,
            2149482519, 2150006810, 2149711899, 2149810203, 2150203395, 2150236165,
            2148761607, 2150268936, 2150301711, 2150367248, 2150334469, 2148761607,
            2150268936, 2150760452, 2150793233, 2150858770, 2150596618, 2150825988,
            2150957065, 2151317514, 2151350303, 2151415840, 2151383050, 2151317514,
            2151350303, 2151579680, 2151743516, 2151776285, 2151841822, 2151809052,
            2152038409, 2151743516, 2151776285, 2152398878, 2151743516, 2151776285,
            2152529950, 2151743516, 2151776285, 2152661022, 2151743516, 2151776285,
            2152792094, 2151317514, 2151350303, 2153087008, 2151743516, 2151776285,
            2153381918, 2153873415, 2153906187, 2154299392, 6848524, 2154332173,
            2154364961,
        ],
        shift_nonterm_offsets: &[
            0, 0, 5, 6, 6, 6, 13, 13, 15, 15, 15, 15, 17, 17, 17, 17, 17, 23, 24, 24, 27,
            27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 28, 28, 28, 28,
            28, 28, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 32, 32, 34, 34,
            34, 34, 38, 38, 38, 38, 39, 39, 40, 40, 40, 40, 41, 41, 41, 41, 41, 41, 41,
            41, 41, 41, 41, 41, 47, 47, 47, 47, 50, 50, 53, 53, 54, 54, 54, 54, 54, 54,
            54, 54, 54, 54, 54, 55, 55, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 59,
            59, 59, 59, 60, 60, 60, 60, 63, 63, 63, 63, 63, 63, 66, 66, 66, 67, 67, 67,
            67, 67, 67, 67, 68, 68, 68, 68, 68, 68, 68, 68, 68, 68, 71, 71, 71, 71, 74,
            74, 74, 74, 77, 77, 77, 77, 80, 80, 80, 80, 80, 80, 80, 80, 83, 83, 83, 83,
            83, 83, 83, 83, 83, 83, 86, 86, 86, 86, 86, 86, 88, 88, 88, 88, 88, 88, 88,
            88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 92,
            92, 92, 92,
        ],
        reduce_data: &[
            2, 1, 3, 2, 1, 2, 3, 1, 104, 4, 1, 104, 16, 1, 104, 38, 1, 104, 45, 1, 104,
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
            44, 1, 43, 45, 1, 43, 3, 1, 118, 18, 1, 118, 0, 1, 110, 11, 1, 110, 13, 1,
            110, 20, 1, 110, 45, 1, 110, 0, 1, 109, 11, 1, 109, 13, 1, 109, 20, 1, 109,
            45, 1, 109, 20, 1, 114, 0, 1, 15, 11, 1, 15, 13, 1, 15, 20, 1, 15, 0, 1, 16,
            11, 1, 16, 13, 1, 16, 20, 1, 16, 0, 1, 17, 11, 1, 17, 13, 1, 17, 20, 1, 17,
            0, 1, 21, 11, 1, 21, 13, 1, 21, 20, 1, 21, 0, 1, 22, 11, 1, 22, 13, 1, 22,
            20, 1, 22, 0, 1, 23, 11, 1, 23, 13, 1, 23, 20, 1, 23, 0, 1, 18, 11, 1, 18,
            13, 1, 18, 20, 1, 18, 0, 1, 19, 11, 1, 19, 13, 1, 19, 20, 1, 19, 0, 1, 20,
            11, 1, 20, 13, 1, 20, 20, 1, 20, 0, 1, 25, 3, 1, 25, 4, 1, 25, 7, 1, 25, 8,
            1, 25, 9, 1, 25, 11, 1, 25, 12, 1, 25, 13, 1, 25, 14, 1, 25, 16, 1, 25, 17,
            1, 25, 18, 1, 25, 19, 1, 25, 38, 1, 25, 39, 1, 25, 40, 1, 25, 41, 1, 25, 42,
            1, 25, 43, 1, 25, 44, 1, 25, 45, 1, 25, 0, 1, 111, 11, 1, 111, 13, 1, 111,
            20, 1, 111, 20, 1, 113, 0, 1, 112, 11, 1, 112, 13, 1, 112, 20, 1, 112, 0, 1,
            24, 3, 1, 24, 4, 1, 24, 7, 1, 24, 8, 1, 24, 9, 1, 24, 11, 1, 24, 12, 1, 24,
            13, 1, 24, 14, 1, 24, 16, 1, 24, 17, 1, 24, 18, 1, 24, 19, 1, 24, 38, 1, 24,
            39, 1, 24, 40, 1, 24, 41, 1, 24, 42, 1, 24, 43, 1, 24, 44, 1, 24, 45, 1, 24,
            0, 1, 37, 3, 1, 37, 4, 1, 37, 7, 1, 37, 8, 1, 37, 9, 1, 37, 11, 1, 37, 12, 1,
            37, 13, 1, 37, 14, 1, 37, 16, 1, 37, 17, 1, 37, 18, 1, 37, 19, 1, 37, 38, 1,
            37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44, 1, 37, 45, 1,
            37, 0, 1, 39, 3, 1, 39, 4, 1, 39, 7, 1, 39, 8, 1, 39, 9, 1, 39, 11, 1, 39,
            12, 1, 39, 13, 1, 39, 14, 1, 39, 16, 1, 39, 17, 1, 39, 18, 1, 39, 19, 1, 39,
            38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1, 39, 44, 1, 39,
            45, 1, 39, 0, 1, 115, 3, 1, 115, 7, 1, 115, 8, 1, 115, 11, 1, 115, 12, 1,
            115, 13, 1, 115, 14, 1, 115, 17, 1, 115, 18, 1, 115, 19, 1, 115, 0, 1, 30, 3,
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
            44, 44, 1, 44, 45, 1, 44, 3, 1, 117, 18, 1, 117, 0, 1, 116, 3, 1, 116, 7, 1,
            116, 8, 1, 116, 11, 1, 116, 12, 1, 116, 13, 1, 116, 14, 1, 116, 17, 1, 116,
            18, 1, 116, 19, 1, 116, 3, 1, 119, 18, 1, 119, 18, 1, 121, 3, 1, 118, 18, 1,
            118, 3, 1, 120, 18, 1, 120, 0, 1, 38, 3, 1, 38, 4, 1, 38, 7, 1, 38, 8, 1, 38,
            9, 1, 38, 11, 1, 38, 12, 1, 38, 13, 1, 38, 14, 1, 38, 16, 1, 38, 17, 1, 38,
            18, 1, 38, 19, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38,
            43, 1, 38, 44, 1, 38, 45, 1, 38, 18, 1, 123, 18, 1, 122, 18, 1, 125, 18, 1,
            124, 0, 1, 46, 3, 1, 46, 4, 1, 46, 7, 1, 46, 8, 1, 46, 9, 1, 46, 11, 1, 46,
            12, 1, 46, 13, 1, 46, 14, 1, 46, 16, 1, 46, 17, 1, 46, 18, 1, 46, 19, 1, 46,
            38, 1, 46, 39, 1, 46, 40, 1, 46, 41, 1, 46, 42, 1, 46, 43, 1, 46, 44, 1, 46,
            45, 1, 46, 18, 1, 125, 0, 1, 47, 3, 1, 47, 4, 1, 47, 7, 1, 47, 8, 1, 47, 9,
            1, 47, 11, 1, 47, 12, 1, 47, 13, 1, 47, 14, 1, 47, 16, 1, 47, 17, 1, 47, 18,
            1, 47, 19, 1, 47, 38, 1, 47, 39, 1, 47, 40, 1, 47, 41, 1, 47, 42, 1, 47, 43,
            1, 47, 44, 1, 47, 45, 1, 47, 0, 1, 49, 3, 1, 49, 4, 1, 49, 7, 1, 49, 8, 1,
            49, 9, 1, 49, 11, 1, 49, 12, 1, 49, 13, 1, 49, 14, 1, 49, 16, 1, 49, 17, 1,
            49, 18, 1, 49, 19, 1, 49, 38, 1, 49, 39, 1, 49, 40, 1, 49, 41, 1, 49, 42, 1,
            49, 43, 1, 49, 44, 1, 49, 45, 1, 49, 0, 1, 48, 3, 1, 48, 4, 1, 48, 7, 1, 48,
            8, 1, 48, 9, 1, 48, 11, 1, 48, 12, 1, 48, 13, 1, 48, 14, 1, 48, 16, 1, 48,
            17, 1, 48, 18, 1, 48, 19, 1, 48, 38, 1, 48, 39, 1, 48, 40, 1, 48, 41, 1, 48,
            42, 1, 48, 43, 1, 48, 44, 1, 48, 45, 1, 48, 0, 1, 45, 3, 1, 45, 4, 1, 45, 7,
            1, 45, 8, 1, 45, 9, 1, 45, 11, 1, 45, 12, 1, 45, 13, 1, 45, 14, 1, 45, 16, 1,
            45, 17, 1, 45, 18, 1, 45, 19, 1, 45, 38, 1, 45, 39, 1, 45, 40, 1, 45, 41, 1,
            45, 42, 1, 45, 43, 1, 45, 44, 1, 45, 45, 1, 45, 0, 1, 14, 3, 1, 14, 4, 1, 14,
            7, 1, 14, 8, 1, 14, 11, 1, 14, 12, 1, 14, 13, 1, 14, 14, 1, 14, 16, 1, 14,
            17, 1, 14, 19, 1, 14, 38, 1, 14, 45, 1, 14, 0, 1, 13, 3, 1, 13, 4, 1, 13, 7,
            1, 13, 8, 1, 13, 11, 1, 13, 12, 1, 13, 13, 1, 13, 14, 1, 13, 16, 1, 13, 17,
            1, 13, 19, 1, 13, 38, 1, 13, 45, 1, 13, 3, 1, 104, 4, 1, 104, 16, 1, 104, 38,
            1, 104, 45, 1, 104, 3, 1, 4, 38, 1, 4, 45, 1, 4, 0, 1, 101, 3, 1, 101, 4, 1,
            101, 7, 1, 101, 8, 1, 101, 11, 1, 101, 12, 1, 101, 13, 1, 101, 14, 1, 101,
            16, 1, 101, 17, 1, 101, 19, 1, 101, 38, 1, 101, 45, 1, 101, 0, 1, 12, 3, 1,
            12, 4, 1, 12, 7, 1, 12, 8, 1, 12, 11, 1, 12, 12, 1, 12, 13, 1, 12, 14, 1, 12,
            16, 1, 12, 17, 1, 12, 19, 1, 12, 38, 1, 12, 45, 1, 12, 3, 1, 103, 4, 1, 103,
            16, 1, 103, 38, 1, 103, 45, 1, 103, 0, 1, 102, 3, 1, 102, 4, 1, 102, 7, 1,
            102, 8, 1, 102, 11, 1, 102, 12, 1, 102, 13, 1, 102, 14, 1, 102, 16, 1, 102,
            17, 1, 102, 19, 1, 102, 38, 1, 102, 45, 1, 102, 3, 1, 108, 16, 1, 108, 38, 1,
            108, 45, 1, 108, 0, 1, 53, 3, 1, 53, 4, 1, 53, 11, 1, 53, 13, 1, 53, 16, 1,
            53, 38, 1, 53, 45, 1, 53, 0, 1, 54, 3, 1, 54, 4, 1, 54, 11, 1, 54, 13, 1, 54,
            16, 1, 54, 38, 1, 54, 45, 1, 54, 0, 1, 55, 3, 1, 55, 4, 1, 55, 11, 1, 55, 13,
            1, 55, 16, 1, 55, 38, 1, 55, 45, 1, 55, 3, 1, 8, 4, 1, 8, 16, 1, 8, 38, 1, 8,
            45, 1, 8, 3, 1, 7, 4, 1, 7, 16, 1, 7, 38, 1, 7, 45, 1, 7, 3, 1, 9, 4, 1, 9,
            16, 1, 9, 38, 1, 9, 45, 1, 9, 3, 1, 10, 4, 1, 10, 16, 1, 10, 38, 1, 10, 45,
            1, 10, 3, 1, 11, 4, 1, 11, 16, 1, 11, 38, 1, 11, 45, 1, 11, 3, 1, 105, 4, 1,
            105, 16, 1, 105, 38, 1, 105, 45, 1, 105, 3, 1, 107, 16, 1, 107, 38, 1, 107,
            45, 1, 107, 3, 1, 106, 4, 1, 106, 16, 1, 106, 38, 1, 106, 45, 1, 106, 3, 1,
            52, 38, 1, 52, 3, 1, 50, 38, 1, 50, 45, 1, 50, 3, 1, 51, 38, 1, 51, 45, 1,
            51, 3, 1, 6, 38, 1, 6, 45, 1, 6, 0, 1, 0, 4, 1, 0, 46, 1, 0, 0, 1, 1, 4, 1,
            1, 46, 1, 1, 3, 1, 5, 38, 1, 5, 45, 1, 5, 0, 1, 96, 4, 1, 96, 46, 1, 96, 0,
            1, 75, 4, 1, 75, 46, 1, 75, 0, 1, 173, 11, 1, 173, 13, 1, 173, 38, 1, 173,
            38, 1, 175, 0, 1, 174, 11, 1, 174, 13, 1, 174, 38, 1, 174, 0, 1, 74, 4, 1,
            74, 46, 1, 74, 0, 1, 77, 4, 1, 77, 46, 1, 77, 0, 1, 76, 4, 1, 76, 46, 1, 76,
            0, 1, 64, 4, 1, 64, 46, 1, 64, 0, 1, 170, 1, 1, 170, 2, 1, 170, 3, 1, 170, 4,
            1, 170, 5, 1, 170, 6, 1, 170, 7, 1, 170, 8, 1, 170, 9, 1, 170, 10, 1, 170,
            11, 1, 170, 12, 1, 170, 13, 1, 170, 14, 1, 170, 15, 1, 170, 16, 1, 170, 17,
            1, 170, 18, 1, 170, 19, 1, 170, 20, 1, 170, 21, 1, 170, 22, 1, 170, 23, 1,
            170, 24, 1, 170, 25, 1, 170, 26, 1, 170, 27, 1, 170, 28, 1, 170, 29, 1, 170,
            30, 1, 170, 31, 1, 170, 32, 1, 170, 33, 1, 170, 34, 1, 170, 35, 1, 170, 36,
            1, 170, 37, 1, 170, 38, 1, 170, 39, 1, 170, 40, 1, 170, 41, 1, 170, 42, 1,
            170, 43, 1, 170, 44, 1, 170, 38, 1, 172, 0, 1, 171, 1, 1, 171, 2, 1, 171, 3,
            1, 171, 4, 1, 171, 5, 1, 171, 6, 1, 171, 7, 1, 171, 8, 1, 171, 9, 1, 171, 10,
            1, 171, 11, 1, 171, 12, 1, 171, 13, 1, 171, 14, 1, 171, 15, 1, 171, 16, 1,
            171, 17, 1, 171, 18, 1, 171, 19, 1, 171, 20, 1, 171, 21, 1, 171, 22, 1, 171,
            23, 1, 171, 24, 1, 171, 25, 1, 171, 26, 1, 171, 27, 1, 171, 28, 1, 171, 29,
            1, 171, 30, 1, 171, 31, 1, 171, 32, 1, 171, 33, 1, 171, 34, 1, 171, 35, 1,
            171, 36, 1, 171, 37, 1, 171, 38, 1, 171, 39, 1, 171, 40, 1, 171, 41, 1, 171,
            42, 1, 171, 43, 1, 171, 44, 1, 171, 0, 1, 63, 4, 1, 63, 46, 1, 63, 0, 1, 65,
            4, 1, 65, 46, 1, 65, 38, 1, 52, 0, 1, 66, 4, 1, 66, 46, 1, 66, 0, 1, 67, 4,
            1, 67, 46, 1, 67, 0, 1, 68, 4, 1, 68, 46, 1, 68, 0, 1, 69, 4, 1, 69, 46, 1,
            69, 0, 1, 71, 4, 1, 71, 46, 1, 71, 0, 1, 70, 4, 1, 70, 46, 1, 70, 0, 1, 73,
            4, 1, 73, 46, 1, 73, 0, 1, 72, 4, 1, 72, 46, 1, 72, 0, 1, 81, 4, 1, 81, 46,
            1, 81, 0, 1, 80, 4, 1, 80, 46, 1, 80, 0, 1, 83, 4, 1, 83, 46, 1, 83, 0, 1,
            82, 4, 1, 82, 46, 1, 82, 0, 1, 84, 4, 1, 84, 46, 1, 84, 0, 1, 85, 4, 1, 85,
            46, 1, 85, 0, 1, 79, 4, 1, 79, 46, 1, 79, 0, 1, 78, 4, 1, 78, 46, 1, 78, 0,
            1, 86, 4, 1, 86, 46, 1, 86, 0, 1, 87, 4, 1, 87, 46, 1, 87, 0, 1, 89, 4, 1,
            89, 46, 1, 89, 0, 1, 88, 4, 1, 88, 46, 1, 88, 18, 1, 56, 18, 1, 57, 18, 1,
            58, 18, 1, 61, 18, 1, 59, 18, 1, 60, 0, 1, 94, 4, 1, 94, 46, 1, 94, 18, 1,
            62, 0, 1, 93, 4, 1, 93, 46, 1, 93, 0, 1, 92, 4, 1, 92, 46, 1, 92, 0, 1, 95,
            4, 1, 95, 46, 1, 95, 0, 1, 90, 4, 1, 90, 46, 1, 90, 0, 1, 91, 4, 1, 91, 46,
            1, 91, 0, 1, 97, 4, 1, 97, 46, 1, 97, 0, 1, 98, 4, 1, 98, 46, 1, 98, 46, 1,
            176, 46, 1, 177,
        ],
        reduce_offsets: &[
            0, 0, 0, 3, 6, 6, 21, 81, 81, 147, 213, 213, 213, 279, 345, 411, 477, 483,
            498, 513, 516, 528, 528, 540, 552, 564, 564, 576, 588, 600, 600, 612, 624,
            624, 690, 702, 705, 717, 717, 783, 849, 849, 849, 849, 915, 948, 1011, 1077,
            1140, 1206, 1269, 1335, 1401, 1464, 1530, 1530, 1581, 1587, 1620, 1626, 1629,
            1635, 1641, 1641, 1707, 1710, 1713, 1716, 1719, 1719, 1785, 1788, 1788, 1854,
            1854, 1920, 1920, 1986, 1986, 2052, 2094, 2136, 2136, 2151, 2160, 2202, 2244,
            2259, 2301, 2313, 2313, 2313, 2337, 2361, 2385, 2400, 2415, 2415, 2430, 2445,
            2460, 2475, 2487, 2502, 2508, 2517, 2526, 2535, 2544, 2544, 2553, 2562, 2562,
            2562, 2571, 2571, 2571, 2580, 2592, 2595, 2607, 2607, 2616, 2616, 2616, 2625,
            2625, 2634, 2634, 2634, 2643, 2778, 2781, 2916, 2916, 2925, 2925, 2934, 2934,
            2937, 2937, 2946, 2946, 2955, 2955, 2955, 2964, 2964, 2973, 2973, 2982, 2982,
            2991, 2991, 3000, 3000, 3009, 3009, 3018, 3018, 3027, 3027, 3036, 3036, 3045,
            3045, 3054, 3054, 3063, 3063, 3063, 3072, 3072, 3081, 3081, 3081, 3090, 3090,
            3099, 3099, 3108, 3108, 3117, 3117, 3117, 3117, 3120, 3123, 3126, 3126, 3129,
            3132, 3132, 3135, 3135, 3144, 3147, 3147, 3156, 3165, 3165, 3174, 3174, 3174,
            3183, 3183, 3192, 3192, 3201, 3210, 3213, 3216, 3216, 3216,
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
        static ACTIONS: [u32; 10224usize] = Parser::__ROWS
            .actions::<10224usize>(48usize);
        static GOTOS: [u16; 7455usize] = Parser::__ROWS.gotos::<7455usize>(35usize);
        Some(::rusty_lr_core::parser::table::DirectTables {
            width: 48usize,
            goto_width: 35usize,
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
            }; 179usize];
            let mut i = 0;
            while i < 179usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 213usize];
            states[212usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[10, 11, 2, 193, 194, 2, 196, 197, 2];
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
                                let mut values = [const { None }; 6630usize];
                                values[0] = Some(
                                    TermAction::Shift(ShiftTarget::new(1, true)),
                                );
                                values[1] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, true)),
                                );
                                values[5] = Some(
                                    TermAction::Shift(ShiftTarget::new(111, false)),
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
                                values[25] = Some(TermAction::Reduce(104));
                                values[26] = Some(TermAction::Reduce(104));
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
                                values[38] = Some(TermAction::Reduce(104));
                                values[39] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[41] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[60] = Some(TermAction::Reduce(104));
                                values[67] = Some(TermAction::Reduce(104));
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
                                    TermAction::Shift(ShiftTarget::new(79, true)),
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
                                values[459] = Some(TermAction::Reduce(118));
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
                                values[474] = Some(TermAction::Reduce(118));
                                values[475] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[501] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, true)),
                                );
                                values[502] = Some(TermAction::Reduce(110));
                                values[508] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, true)),
                                );
                                values[513] = Some(TermAction::Reduce(110));
                                values[515] = Some(TermAction::Reduce(110));
                                values[522] = Some(TermAction::Reduce(110));
                                values[547] = Some(TermAction::Reduce(110));
                                values[548] = Some(TermAction::Reduce(109));
                                values[559] = Some(TermAction::Reduce(109));
                                values[561] = Some(TermAction::Reduce(109));
                                values[568] = Some(TermAction::Reduce(109));
                                values[593] = Some(TermAction::Reduce(109));
                                values[594] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, true)),
                                );
                                values[605] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, true)),
                                );
                                values[607] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, true)),
                                );
                                values[614] = Some(TermAction::Reduce(114));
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
                                values[1062] = Some(TermAction::Reduce(111));
                                values[1073] = Some(TermAction::Reduce(111));
                                values[1075] = Some(TermAction::Reduce(111));
                                values[1082] = Some(TermAction::Reduce(111));
                                values[1083] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, true)),
                                );
                                values[1094] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, true)),
                                );
                                values[1096] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, true)),
                                );
                                values[1103] = Some(TermAction::Reduce(113));
                                values[1104] = Some(TermAction::Reduce(112));
                                values[1115] = Some(TermAction::Reduce(112));
                                values[1117] = Some(TermAction::Reduce(112));
                                values[1124] = Some(TermAction::Reduce(112));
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
                                values[1321] = Some(TermAction::Reduce(115));
                                values[1324] = Some(TermAction::Reduce(115));
                                values[1328] = Some(TermAction::Reduce(115));
                                values[1329] = Some(TermAction::Reduce(115));
                                values[1332] = Some(TermAction::Reduce(115));
                                values[1333] = Some(TermAction::Reduce(115));
                                values[1334] = Some(TermAction::Reduce(115));
                                values[1335] = Some(TermAction::Reduce(115));
                                values[1338] = Some(TermAction::Reduce(115));
                                values[1339] = Some(TermAction::Reduce(115));
                                values[1340] = Some(TermAction::Reduce(115));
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
                                values[1849] = Some(TermAction::Reduce(117));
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
                                values[1864] = Some(TermAction::Reduce(117));
                                values[1865] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1866] = Some(TermAction::Reduce(116));
                                values[1869] = Some(TermAction::Reduce(116));
                                values[1873] = Some(TermAction::Reduce(116));
                                values[1874] = Some(TermAction::Reduce(116));
                                values[1877] = Some(TermAction::Reduce(116));
                                values[1878] = Some(TermAction::Reduce(116));
                                values[1879] = Some(TermAction::Reduce(116));
                                values[1880] = Some(TermAction::Reduce(116));
                                values[1883] = Some(TermAction::Reduce(116));
                                values[1884] = Some(TermAction::Reduce(116));
                                values[1885] = Some(TermAction::Reduce(116));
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
                                values[1911] = Some(TermAction::Reduce(119));
                                values[1926] = Some(TermAction::Reduce(119));
                                values[1927] = Some(
                                    TermAction::Shift(ShiftTarget::new(60, false)),
                                );
                                values[1942] = Some(TermAction::Reduce(121));
                                values[1943] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[1946] = Some(TermAction::Reduce(118));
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
                                values[1961] = Some(TermAction::Reduce(118));
                                values[1962] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1963] = Some(TermAction::Reduce(120));
                                values[1978] = Some(TermAction::Reduce(120));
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
                                values[2035] = Some(TermAction::Reduce(123));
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
                                    TermAction::Shift(ShiftTarget::new(75, true)),
                                );
                                values[2063] = Some(TermAction::Reduce(122));
                                values[2084] = Some(
                                    TermAction::Shift(ShiftTarget::new(66, false)),
                                );
                                values[2085] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[2090] = Some(
                                    TermAction::Shift(ShiftTarget::new(73, true)),
                                );
                                values[2091] = Some(TermAction::Reduce(125));
                                values[2114] = Some(
                                    TermAction::Shift(ShiftTarget::new(67, true)),
                                );
                                values[2115] = Some(TermAction::Reduce(124));
                                values[2116] = Some(
                                    TermAction::Shift(ShiftTarget::new(69, false)),
                                );
                                values[2117] = Some(TermAction::Reduce(46));
                                values[2120] = Some(TermAction::Reduce(46));
                                values[2121] = Some(TermAction::Reduce(46));
                                values[2124] = Some(TermAction::Reduce(46));
                                values[2125] = Some(TermAction::Reduce(46));
                                values[2126] = Some(TermAction::Reduce(46));
                                values[2128] = Some(TermAction::Reduce(46));
                                values[2129] = Some(TermAction::Reduce(46));
                                values[2130] = Some(TermAction::Reduce(46));
                                values[2131] = Some(TermAction::Reduce(46));
                                values[2133] = Some(TermAction::Reduce(46));
                                values[2134] = Some(TermAction::Reduce(46));
                                values[2135] = Some(TermAction::Reduce(46));
                                values[2136] = Some(TermAction::Reduce(46));
                                values[2155] = Some(TermAction::Reduce(46));
                                values[2156] = Some(TermAction::Reduce(46));
                                values[2157] = Some(TermAction::Reduce(46));
                                values[2158] = Some(TermAction::Reduce(46));
                                values[2159] = Some(TermAction::Reduce(46));
                                values[2160] = Some(TermAction::Reduce(46));
                                values[2161] = Some(TermAction::Reduce(46));
                                values[2162] = Some(TermAction::Reduce(46));
                                values[2163] = Some(TermAction::Reduce(125));
                                values[2186] = Some(
                                    TermAction::Shift(ShiftTarget::new(67, true)),
                                );
                                values[2187] = Some(
                                    TermAction::Shift(ShiftTarget::new(72, false)),
                                );
                                values[2188] = Some(TermAction::Reduce(47));
                                values[2191] = Some(TermAction::Reduce(47));
                                values[2192] = Some(TermAction::Reduce(47));
                                values[2195] = Some(TermAction::Reduce(47));
                                values[2196] = Some(TermAction::Reduce(47));
                                values[2197] = Some(TermAction::Reduce(47));
                                values[2199] = Some(TermAction::Reduce(47));
                                values[2200] = Some(TermAction::Reduce(47));
                                values[2201] = Some(TermAction::Reduce(47));
                                values[2202] = Some(TermAction::Reduce(47));
                                values[2204] = Some(TermAction::Reduce(47));
                                values[2205] = Some(TermAction::Reduce(47));
                                values[2206] = Some(TermAction::Reduce(47));
                                values[2207] = Some(TermAction::Reduce(47));
                                values[2226] = Some(TermAction::Reduce(47));
                                values[2227] = Some(TermAction::Reduce(47));
                                values[2228] = Some(TermAction::Reduce(47));
                                values[2229] = Some(TermAction::Reduce(47));
                                values[2230] = Some(TermAction::Reduce(47));
                                values[2231] = Some(TermAction::Reduce(47));
                                values[2232] = Some(TermAction::Reduce(47));
                                values[2233] = Some(TermAction::Reduce(47));
                                values[2234] = Some(
                                    TermAction::Shift(ShiftTarget::new(74, false)),
                                );
                                values[2235] = Some(TermAction::Reduce(49));
                                values[2238] = Some(TermAction::Reduce(49));
                                values[2239] = Some(TermAction::Reduce(49));
                                values[2242] = Some(TermAction::Reduce(49));
                                values[2243] = Some(TermAction::Reduce(49));
                                values[2244] = Some(TermAction::Reduce(49));
                                values[2246] = Some(TermAction::Reduce(49));
                                values[2247] = Some(TermAction::Reduce(49));
                                values[2248] = Some(TermAction::Reduce(49));
                                values[2249] = Some(TermAction::Reduce(49));
                                values[2251] = Some(TermAction::Reduce(49));
                                values[2252] = Some(TermAction::Reduce(49));
                                values[2253] = Some(TermAction::Reduce(49));
                                values[2254] = Some(TermAction::Reduce(49));
                                values[2273] = Some(TermAction::Reduce(49));
                                values[2274] = Some(TermAction::Reduce(49));
                                values[2275] = Some(TermAction::Reduce(49));
                                values[2276] = Some(TermAction::Reduce(49));
                                values[2277] = Some(TermAction::Reduce(49));
                                values[2278] = Some(TermAction::Reduce(49));
                                values[2279] = Some(TermAction::Reduce(49));
                                values[2280] = Some(TermAction::Reduce(49));
                                values[2281] = Some(
                                    TermAction::Shift(ShiftTarget::new(76, false)),
                                );
                                values[2282] = Some(TermAction::Reduce(48));
                                values[2285] = Some(TermAction::Reduce(48));
                                values[2286] = Some(TermAction::Reduce(48));
                                values[2289] = Some(TermAction::Reduce(48));
                                values[2290] = Some(TermAction::Reduce(48));
                                values[2291] = Some(TermAction::Reduce(48));
                                values[2293] = Some(TermAction::Reduce(48));
                                values[2294] = Some(TermAction::Reduce(48));
                                values[2295] = Some(TermAction::Reduce(48));
                                values[2296] = Some(TermAction::Reduce(48));
                                values[2298] = Some(TermAction::Reduce(48));
                                values[2299] = Some(TermAction::Reduce(48));
                                values[2300] = Some(TermAction::Reduce(48));
                                values[2301] = Some(TermAction::Reduce(48));
                                values[2320] = Some(TermAction::Reduce(48));
                                values[2321] = Some(TermAction::Reduce(48));
                                values[2322] = Some(TermAction::Reduce(48));
                                values[2323] = Some(TermAction::Reduce(48));
                                values[2324] = Some(TermAction::Reduce(48));
                                values[2325] = Some(TermAction::Reduce(48));
                                values[2326] = Some(TermAction::Reduce(48));
                                values[2327] = Some(TermAction::Reduce(48));
                                values[2328] = Some(
                                    TermAction::Shift(ShiftTarget::new(78, false)),
                                );
                                values[2329] = Some(TermAction::Reduce(45));
                                values[2332] = Some(TermAction::Reduce(45));
                                values[2333] = Some(TermAction::Reduce(45));
                                values[2336] = Some(TermAction::Reduce(45));
                                values[2337] = Some(TermAction::Reduce(45));
                                values[2338] = Some(TermAction::Reduce(45));
                                values[2340] = Some(TermAction::Reduce(45));
                                values[2341] = Some(TermAction::Reduce(45));
                                values[2342] = Some(TermAction::Reduce(45));
                                values[2343] = Some(TermAction::Reduce(45));
                                values[2345] = Some(TermAction::Reduce(45));
                                values[2346] = Some(TermAction::Reduce(45));
                                values[2347] = Some(TermAction::Reduce(45));
                                values[2348] = Some(TermAction::Reduce(45));
                                values[2367] = Some(TermAction::Reduce(45));
                                values[2368] = Some(TermAction::Reduce(45));
                                values[2369] = Some(TermAction::Reduce(45));
                                values[2370] = Some(TermAction::Reduce(45));
                                values[2371] = Some(TermAction::Reduce(45));
                                values[2372] = Some(TermAction::Reduce(45));
                                values[2373] = Some(TermAction::Reduce(45));
                                values[2374] = Some(TermAction::Reduce(45));
                                values[2375] = Some(TermAction::Reduce(14));
                                values[2378] = Some(TermAction::Reduce(14));
                                values[2379] = Some(TermAction::Reduce(14));
                                values[2382] = Some(TermAction::Reduce(14));
                                values[2383] = Some(TermAction::Reduce(14));
                                values[2386] = Some(TermAction::Reduce(14));
                                values[2387] = Some(TermAction::Reduce(14));
                                values[2388] = Some(TermAction::Reduce(14));
                                values[2389] = Some(TermAction::Reduce(14));
                                values[2391] = Some(TermAction::Reduce(14));
                                values[2392] = Some(TermAction::Reduce(14));
                                values[2394] = Some(TermAction::Reduce(14));
                                values[2413] = Some(TermAction::Reduce(14));
                                values[2420] = Some(TermAction::Reduce(14));
                                values[2421] = Some(TermAction::Reduce(13));
                                values[2424] = Some(TermAction::Reduce(13));
                                values[2425] = Some(TermAction::Reduce(13));
                                values[2428] = Some(TermAction::Reduce(13));
                                values[2429] = Some(TermAction::Reduce(13));
                                values[2432] = Some(TermAction::Reduce(13));
                                values[2433] = Some(TermAction::Reduce(13));
                                values[2434] = Some(TermAction::Reduce(13));
                                values[2435] = Some(TermAction::Reduce(13));
                                values[2437] = Some(TermAction::Reduce(13));
                                values[2438] = Some(TermAction::Reduce(13));
                                values[2440] = Some(TermAction::Reduce(13));
                                values[2459] = Some(TermAction::Reduce(13));
                                values[2460] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[2461] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[2462] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[2463] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[2464] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, true)),
                                );
                                values[2465] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[2466] = Some(TermAction::Reduce(13));
                                values[2467] = Some(
                                    TermAction::Shift(ShiftTarget::new(82, false)),
                                );
                                values[2502] = Some(
                                    TermAction::Shift(ShiftTarget::new(107, false)),
                                );
                                values[2509] = Some(
                                    TermAction::Shift(ShiftTarget::new(108, true)),
                                );
                                values[2510] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, true)),
                                );
                                values[2513] = Some(TermAction::Reduce(104));
                                values[2514] = Some(TermAction::Reduce(104));
                                values[2517] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2518] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[2521] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[2522] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[2523] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[2524] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[2526] = Some(TermAction::Reduce(104));
                                values[2527] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[2529] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[2548] = Some(TermAction::Reduce(104));
                                values[2555] = Some(TermAction::Reduce(104));
                                values[2556] = Some(TermAction::Reduce(4));
                                values[2591] = Some(TermAction::Reduce(4));
                                values[2598] = Some(TermAction::Reduce(4));
                                values[2599] = Some(TermAction::Reduce(101));
                                values[2602] = Some(TermAction::Reduce(101));
                                values[2603] = Some(TermAction::Reduce(101));
                                values[2606] = Some(TermAction::Reduce(101));
                                values[2607] = Some(TermAction::Reduce(101));
                                values[2610] = Some(TermAction::Reduce(101));
                                values[2611] = Some(TermAction::Reduce(101));
                                values[2612] = Some(TermAction::Reduce(101));
                                values[2613] = Some(TermAction::Reduce(101));
                                values[2615] = Some(TermAction::Reduce(101));
                                values[2616] = Some(TermAction::Reduce(101));
                                values[2618] = Some(TermAction::Reduce(101));
                                values[2637] = Some(TermAction::Reduce(101));
                                values[2644] = Some(TermAction::Reduce(101));
                                values[2645] = Some(TermAction::Reduce(12));
                                values[2648] = Some(TermAction::Reduce(12));
                                values[2649] = Some(TermAction::Reduce(12));
                                values[2652] = Some(TermAction::Reduce(12));
                                values[2653] = Some(TermAction::Reduce(12));
                                values[2656] = Some(TermAction::Reduce(12));
                                values[2657] = Some(TermAction::Reduce(12));
                                values[2658] = Some(TermAction::Reduce(12));
                                values[2659] = Some(TermAction::Reduce(12));
                                values[2661] = Some(TermAction::Reduce(12));
                                values[2662] = Some(TermAction::Reduce(12));
                                values[2664] = Some(TermAction::Reduce(12));
                                values[2683] = Some(TermAction::Reduce(12));
                                values[2684] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[2685] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[2686] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[2687] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[2688] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, true)),
                                );
                                values[2689] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[2690] = Some(TermAction::Reduce(12));
                                values[2691] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, true)),
                                );
                                values[2694] = Some(TermAction::Reduce(103));
                                values[2695] = Some(TermAction::Reduce(103));
                                values[2698] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2699] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[2702] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[2703] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[2704] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[2705] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[2707] = Some(TermAction::Reduce(103));
                                values[2708] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[2710] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[2729] = Some(TermAction::Reduce(103));
                                values[2736] = Some(TermAction::Reduce(103));
                                values[2737] = Some(TermAction::Reduce(102));
                                values[2740] = Some(TermAction::Reduce(102));
                                values[2741] = Some(TermAction::Reduce(102));
                                values[2744] = Some(TermAction::Reduce(102));
                                values[2745] = Some(TermAction::Reduce(102));
                                values[2748] = Some(TermAction::Reduce(102));
                                values[2749] = Some(TermAction::Reduce(102));
                                values[2750] = Some(TermAction::Reduce(102));
                                values[2751] = Some(TermAction::Reduce(102));
                                values[2753] = Some(TermAction::Reduce(102));
                                values[2754] = Some(TermAction::Reduce(102));
                                values[2756] = Some(TermAction::Reduce(102));
                                values[2775] = Some(TermAction::Reduce(102));
                                values[2782] = Some(TermAction::Reduce(102));
                                values[2783] = Some(TermAction::Reduce(108));
                                values[2784] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, false)),
                                );
                                values[2796] = Some(TermAction::Reduce(108));
                                values[2818] = Some(TermAction::Reduce(108));
                                values[2825] = Some(TermAction::Reduce(108));
                                values[2826] = Some(
                                    TermAction::Shift(ShiftTarget::new(90, false)),
                                );
                                values[2829] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, false)),
                                );
                                values[2840] = Some(
                                    TermAction::Shift(ShiftTarget::new(99, true)),
                                );
                                values[2841] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, true)),
                                );
                                values[2852] = Some(
                                    TermAction::Shift(ShiftTarget::new(92, true)),
                                );
                                values[2854] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, true)),
                                );
                                values[2886] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, true)),
                                );
                                values[2887] = Some(TermAction::Reduce(53));
                                values[2890] = Some(TermAction::Reduce(53));
                                values[2891] = Some(TermAction::Reduce(53));
                                values[2898] = Some(TermAction::Reduce(53));
                                values[2900] = Some(TermAction::Reduce(53));
                                values[2903] = Some(TermAction::Reduce(53));
                                values[2925] = Some(TermAction::Reduce(53));
                                values[2932] = Some(TermAction::Reduce(53));
                                values[2933] = Some(TermAction::Reduce(54));
                                values[2936] = Some(TermAction::Reduce(54));
                                values[2937] = Some(TermAction::Reduce(54));
                                values[2944] = Some(TermAction::Reduce(54));
                                values[2946] = Some(TermAction::Reduce(54));
                                values[2949] = Some(TermAction::Reduce(54));
                                values[2971] = Some(TermAction::Reduce(54));
                                values[2978] = Some(TermAction::Reduce(54));
                                values[2979] = Some(TermAction::Reduce(55));
                                values[2982] = Some(TermAction::Reduce(55));
                                values[2983] = Some(TermAction::Reduce(55));
                                values[2990] = Some(TermAction::Reduce(55));
                                values[2992] = Some(TermAction::Reduce(55));
                                values[2995] = Some(TermAction::Reduce(55));
                                values[3017] = Some(TermAction::Reduce(55));
                                values[3024] = Some(TermAction::Reduce(55));
                                values[3025] = Some(TermAction::Reduce(8));
                                values[3026] = Some(TermAction::Reduce(8));
                                values[3038] = Some(TermAction::Reduce(8));
                                values[3060] = Some(TermAction::Reduce(8));
                                values[3067] = Some(TermAction::Reduce(8));
                                values[3068] = Some(TermAction::Reduce(7));
                                values[3069] = Some(TermAction::Reduce(7));
                                values[3081] = Some(TermAction::Reduce(7));
                                values[3103] = Some(TermAction::Reduce(7));
                                values[3110] = Some(TermAction::Reduce(7));
                                values[3111] = Some(
                                    TermAction::Shift(ShiftTarget::new(97, true)),
                                );
                                values[3146] = Some(
                                    TermAction::Shift(ShiftTarget::new(98, true)),
                                );
                                values[3147] = Some(TermAction::Reduce(9));
                                values[3148] = Some(TermAction::Reduce(9));
                                values[3160] = Some(TermAction::Reduce(9));
                                values[3182] = Some(TermAction::Reduce(9));
                                values[3189] = Some(TermAction::Reduce(9));
                                values[3190] = Some(TermAction::Reduce(10));
                                values[3191] = Some(TermAction::Reduce(10));
                                values[3203] = Some(TermAction::Reduce(10));
                                values[3225] = Some(TermAction::Reduce(10));
                                values[3232] = Some(TermAction::Reduce(10));
                                values[3233] = Some(TermAction::Reduce(11));
                                values[3234] = Some(TermAction::Reduce(11));
                                values[3246] = Some(TermAction::Reduce(11));
                                values[3268] = Some(TermAction::Reduce(11));
                                values[3275] = Some(TermAction::Reduce(11));
                                values[3276] = Some(TermAction::Reduce(105));
                                values[3277] = Some(TermAction::Reduce(105));
                                values[3289] = Some(TermAction::Reduce(105));
                                values[3311] = Some(TermAction::Reduce(105));
                                values[3318] = Some(TermAction::Reduce(105));
                                values[3319] = Some(TermAction::Reduce(107));
                                values[3320] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, false)),
                                );
                                values[3332] = Some(TermAction::Reduce(107));
                                values[3354] = Some(TermAction::Reduce(107));
                                values[3361] = Some(TermAction::Reduce(107));
                                values[3362] = Some(TermAction::Reduce(106));
                                values[3363] = Some(TermAction::Reduce(106));
                                values[3375] = Some(TermAction::Reduce(106));
                                values[3397] = Some(TermAction::Reduce(106));
                                values[3404] = Some(TermAction::Reduce(106));
                                values[3405] = Some(TermAction::Reduce(52));
                                values[3418] = Some(
                                    TermAction::Shift(ShiftTarget::new(104, true)),
                                );
                                values[3440] = Some(TermAction::Reduce(52));
                                values[3447] = Some(
                                    TermAction::Shift(ShiftTarget::new(105, true)),
                                );
                                values[3448] = Some(TermAction::Reduce(50));
                                values[3483] = Some(TermAction::Reduce(50));
                                values[3490] = Some(TermAction::Reduce(50));
                                values[3491] = Some(TermAction::Reduce(51));
                                values[3526] = Some(TermAction::Reduce(51));
                                values[3533] = Some(TermAction::Reduce(51));
                                values[3534] = Some(TermAction::Reduce(6));
                                values[3569] = Some(TermAction::Reduce(6));
                                values[3576] = Some(TermAction::Reduce(6));
                                values[3577] = Some(TermAction::Reduce(0));
                                values[3581] = Some(TermAction::Reduce(0));
                                values[3623] = Some(TermAction::Reduce(0));
                                values[3624] = Some(
                                    TermAction::Shift(ShiftTarget::new(109, false)),
                                );
                                values[3625] = Some(TermAction::Reduce(1));
                                values[3629] = Some(TermAction::Reduce(1));
                                values[3671] = Some(TermAction::Reduce(1));
                                values[3672] = Some(TermAction::Reduce(5));
                                values[3707] = Some(TermAction::Reduce(5));
                                values[3714] = Some(TermAction::Reduce(5));
                                values[3715] = Some(
                                    TermAction::Shift(ShiftTarget::new(112, true)),
                                );
                                values[3736] = Some(
                                    TermAction::Shift(ShiftTarget::new(114, false)),
                                );
                                values[3737] = Some(
                                    TermAction::Shift(ShiftTarget::new(122, false)),
                                );
                                values[3738] = Some(
                                    TermAction::Shift(ShiftTarget::new(127, false)),
                                );
                                values[3739] = Some(
                                    TermAction::Shift(ShiftTarget::new(137, false)),
                                );
                                values[3740] = Some(
                                    TermAction::Shift(ShiftTarget::new(143, false)),
                                );
                                values[3741] = Some(
                                    TermAction::Shift(ShiftTarget::new(148, false)),
                                );
                                values[3742] = Some(
                                    TermAction::Shift(ShiftTarget::new(152, false)),
                                );
                                values[3743] = Some(
                                    TermAction::Shift(ShiftTarget::new(156, false)),
                                );
                                values[3744] = Some(
                                    TermAction::Shift(ShiftTarget::new(160, false)),
                                );
                                values[3745] = Some(
                                    TermAction::Shift(ShiftTarget::new(164, true)),
                                );
                                values[3747] = Some(
                                    TermAction::Shift(ShiftTarget::new(168, false)),
                                );
                                values[3748] = Some(
                                    TermAction::Shift(ShiftTarget::new(173, false)),
                                );
                                values[3750] = Some(
                                    TermAction::Shift(ShiftTarget::new(178, true)),
                                );
                                values[3751] = Some(
                                    TermAction::Shift(ShiftTarget::new(182, false)),
                                );
                                values[3752] = Some(
                                    TermAction::Shift(ShiftTarget::new(201, false)),
                                );
                                values[3760] = Some(
                                    TermAction::Shift(ShiftTarget::new(206, true)),
                                );
                                values[3761] = Some(
                                    TermAction::Shift(ShiftTarget::new(113, false)),
                                );
                                values[3762] = Some(TermAction::Reduce(96));
                                values[3766] = Some(TermAction::Reduce(96));
                                values[3808] = Some(TermAction::Reduce(96));
                                values[3809] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, true)),
                                );
                                values[3820] = Some(
                                    TermAction::Shift(ShiftTarget::new(92, true)),
                                );
                                values[3822] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, true)),
                                );
                                values[3854] = Some(
                                    TermAction::Shift(ShiftTarget::new(115, true)),
                                );
                                values[3855] = Some(
                                    TermAction::Shift(ShiftTarget::new(116, false)),
                                );
                                values[3856] = Some(TermAction::Reduce(75));
                                values[3860] = Some(TermAction::Reduce(75));
                                values[3902] = Some(TermAction::Reduce(75));
                                values[3903] = Some(TermAction::Reduce(173));
                                values[3914] = Some(TermAction::Reduce(173));
                                values[3916] = Some(TermAction::Reduce(173));
                                values[3941] = Some(TermAction::Reduce(173));
                                values[3942] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, true)),
                                );
                                values[3953] = Some(
                                    TermAction::Shift(ShiftTarget::new(92, true)),
                                );
                                values[3955] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, true)),
                                );
                                values[3980] = Some(TermAction::Reduce(175));
                                values[3981] = Some(TermAction::Reduce(174));
                                values[3992] = Some(TermAction::Reduce(174));
                                values[3994] = Some(TermAction::Reduce(174));
                                values[4019] = Some(TermAction::Reduce(174));
                                values[4020] = Some(
                                    TermAction::Shift(ShiftTarget::new(121, false)),
                                );
                                values[4021] = Some(TermAction::Reduce(74));
                                values[4025] = Some(TermAction::Reduce(74));
                                values[4067] = Some(TermAction::Reduce(74));
                                values[4068] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, true)),
                                );
                                values[4079] = Some(
                                    TermAction::Shift(ShiftTarget::new(92, true)),
                                );
                                values[4081] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, true)),
                                );
                                values[4113] = Some(
                                    TermAction::Shift(ShiftTarget::new(123, true)),
                                );
                                values[4114] = Some(
                                    TermAction::Shift(ShiftTarget::new(124, false)),
                                );
                                values[4115] = Some(TermAction::Reduce(77));
                                values[4119] = Some(TermAction::Reduce(77));
                                values[4161] = Some(TermAction::Reduce(77));
                                values[4162] = Some(
                                    TermAction::Shift(ShiftTarget::new(126, false)),
                                );
                                values[4163] = Some(TermAction::Reduce(76));
                                values[4167] = Some(TermAction::Reduce(76));
                                values[4209] = Some(TermAction::Reduce(76));
                                values[4210] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4255] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, true)),
                                );
                                values[4256] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4257] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4258] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4259] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4260] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4261] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4262] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4263] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4264] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4265] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4266] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4267] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4268] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4269] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4270] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4271] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4272] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4273] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4274] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4275] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4276] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4277] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4278] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4279] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4280] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4281] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4282] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4283] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4284] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4285] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4286] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4287] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4288] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4289] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4290] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4291] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4292] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4293] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4294] = Some(
                                    TermAction::Shift(ShiftTarget::new(129, false)),
                                );
                                values[4295] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4296] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4297] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4298] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4299] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4300] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4301] = Some(TermAction::Reduce(64));
                                values[4305] = Some(TermAction::Reduce(64));
                                values[4347] = Some(TermAction::Reduce(64));
                                values[4348] = Some(TermAction::Reduce(170));
                                values[4349] = Some(TermAction::Reduce(170));
                                values[4350] = Some(TermAction::Reduce(170));
                                values[4351] = Some(TermAction::Reduce(170));
                                values[4352] = Some(TermAction::Reduce(170));
                                values[4353] = Some(TermAction::Reduce(170));
                                values[4354] = Some(TermAction::Reduce(170));
                                values[4355] = Some(TermAction::Reduce(170));
                                values[4356] = Some(TermAction::Reduce(170));
                                values[4357] = Some(TermAction::Reduce(170));
                                values[4358] = Some(TermAction::Reduce(170));
                                values[4359] = Some(TermAction::Reduce(170));
                                values[4360] = Some(TermAction::Reduce(170));
                                values[4361] = Some(TermAction::Reduce(170));
                                values[4362] = Some(TermAction::Reduce(170));
                                values[4363] = Some(TermAction::Reduce(170));
                                values[4364] = Some(TermAction::Reduce(170));
                                values[4365] = Some(TermAction::Reduce(170));
                                values[4366] = Some(TermAction::Reduce(170));
                                values[4367] = Some(TermAction::Reduce(170));
                                values[4368] = Some(TermAction::Reduce(170));
                                values[4369] = Some(TermAction::Reduce(170));
                                values[4370] = Some(TermAction::Reduce(170));
                                values[4371] = Some(TermAction::Reduce(170));
                                values[4372] = Some(TermAction::Reduce(170));
                                values[4373] = Some(TermAction::Reduce(170));
                                values[4374] = Some(TermAction::Reduce(170));
                                values[4375] = Some(TermAction::Reduce(170));
                                values[4376] = Some(TermAction::Reduce(170));
                                values[4377] = Some(TermAction::Reduce(170));
                                values[4378] = Some(TermAction::Reduce(170));
                                values[4379] = Some(TermAction::Reduce(170));
                                values[4380] = Some(TermAction::Reduce(170));
                                values[4381] = Some(TermAction::Reduce(170));
                                values[4382] = Some(TermAction::Reduce(170));
                                values[4383] = Some(TermAction::Reduce(170));
                                values[4384] = Some(TermAction::Reduce(170));
                                values[4385] = Some(TermAction::Reduce(170));
                                values[4386] = Some(TermAction::Reduce(170));
                                values[4387] = Some(TermAction::Reduce(170));
                                values[4388] = Some(TermAction::Reduce(170));
                                values[4389] = Some(TermAction::Reduce(170));
                                values[4390] = Some(TermAction::Reduce(170));
                                values[4391] = Some(TermAction::Reduce(170));
                                values[4392] = Some(TermAction::Reduce(170));
                                values[4393] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4394] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4395] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4396] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4397] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4398] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4399] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4400] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4401] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4402] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4403] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4404] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4405] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4406] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4407] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4408] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4409] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4410] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4411] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4412] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4413] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4414] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4415] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4416] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4417] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4418] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4419] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4420] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4421] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4422] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4423] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4424] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4425] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4426] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4427] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4428] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4429] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4430] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4431] = Some(TermAction::Reduce(172));
                                values[4432] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4433] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4434] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4435] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4436] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4437] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, true)),
                                );
                                values[4438] = Some(TermAction::Reduce(171));
                                values[4439] = Some(TermAction::Reduce(171));
                                values[4440] = Some(TermAction::Reduce(171));
                                values[4441] = Some(TermAction::Reduce(171));
                                values[4442] = Some(TermAction::Reduce(171));
                                values[4443] = Some(TermAction::Reduce(171));
                                values[4444] = Some(TermAction::Reduce(171));
                                values[4445] = Some(TermAction::Reduce(171));
                                values[4446] = Some(TermAction::Reduce(171));
                                values[4447] = Some(TermAction::Reduce(171));
                                values[4448] = Some(TermAction::Reduce(171));
                                values[4449] = Some(TermAction::Reduce(171));
                                values[4450] = Some(TermAction::Reduce(171));
                                values[4451] = Some(TermAction::Reduce(171));
                                values[4452] = Some(TermAction::Reduce(171));
                                values[4453] = Some(TermAction::Reduce(171));
                                values[4454] = Some(TermAction::Reduce(171));
                                values[4455] = Some(TermAction::Reduce(171));
                                values[4456] = Some(TermAction::Reduce(171));
                                values[4457] = Some(TermAction::Reduce(171));
                                values[4458] = Some(TermAction::Reduce(171));
                                values[4459] = Some(TermAction::Reduce(171));
                                values[4460] = Some(TermAction::Reduce(171));
                                values[4461] = Some(TermAction::Reduce(171));
                                values[4462] = Some(TermAction::Reduce(171));
                                values[4463] = Some(TermAction::Reduce(171));
                                values[4464] = Some(TermAction::Reduce(171));
                                values[4465] = Some(TermAction::Reduce(171));
                                values[4466] = Some(TermAction::Reduce(171));
                                values[4467] = Some(TermAction::Reduce(171));
                                values[4468] = Some(TermAction::Reduce(171));
                                values[4469] = Some(TermAction::Reduce(171));
                                values[4470] = Some(TermAction::Reduce(171));
                                values[4471] = Some(TermAction::Reduce(171));
                                values[4472] = Some(TermAction::Reduce(171));
                                values[4473] = Some(TermAction::Reduce(171));
                                values[4474] = Some(TermAction::Reduce(171));
                                values[4475] = Some(TermAction::Reduce(171));
                                values[4476] = Some(TermAction::Reduce(171));
                                values[4477] = Some(TermAction::Reduce(171));
                                values[4478] = Some(TermAction::Reduce(171));
                                values[4479] = Some(TermAction::Reduce(171));
                                values[4480] = Some(TermAction::Reduce(171));
                                values[4481] = Some(TermAction::Reduce(171));
                                values[4482] = Some(TermAction::Reduce(171));
                                values[4483] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, false)),
                                );
                                values[4484] = Some(TermAction::Reduce(63));
                                values[4488] = Some(TermAction::Reduce(63));
                                values[4530] = Some(TermAction::Reduce(63));
                                values[4531] = Some(
                                    TermAction::Shift(ShiftTarget::new(136, false)),
                                );
                                values[4532] = Some(TermAction::Reduce(65));
                                values[4536] = Some(TermAction::Reduce(65));
                                values[4578] = Some(TermAction::Reduce(65));
                                values[4579] = Some(
                                    TermAction::Shift(ShiftTarget::new(138, true)),
                                );
                                values[4624] = Some(
                                    TermAction::Shift(ShiftTarget::new(141, true)),
                                );
                                values[4625] = Some(
                                    TermAction::Shift(ShiftTarget::new(104, true)),
                                );
                                values[4647] = Some(TermAction::Reduce(52));
                                values[4654] = Some(
                                    TermAction::Shift(ShiftTarget::new(105, true)),
                                );
                                values[4655] = Some(
                                    TermAction::Shift(ShiftTarget::new(140, false)),
                                );
                                values[4656] = Some(TermAction::Reduce(66));
                                values[4660] = Some(TermAction::Reduce(66));
                                values[4702] = Some(TermAction::Reduce(66));
                                values[4703] = Some(
                                    TermAction::Shift(ShiftTarget::new(142, false)),
                                );
                                values[4704] = Some(TermAction::Reduce(67));
                                values[4708] = Some(TermAction::Reduce(67));
                                values[4750] = Some(TermAction::Reduce(67));
                                values[4751] = Some(
                                    TermAction::Shift(ShiftTarget::new(144, true)),
                                );
                                values[4796] = Some(
                                    TermAction::Shift(ShiftTarget::new(146, true)),
                                );
                                values[4797] = Some(
                                    TermAction::Shift(ShiftTarget::new(145, false)),
                                );
                                values[4798] = Some(TermAction::Reduce(68));
                                values[4802] = Some(TermAction::Reduce(68));
                                values[4844] = Some(TermAction::Reduce(68));
                                values[4845] = Some(
                                    TermAction::Shift(ShiftTarget::new(147, false)),
                                );
                                values[4846] = Some(TermAction::Reduce(69));
                                values[4850] = Some(TermAction::Reduce(69));
                                values[4892] = Some(TermAction::Reduce(69));
                                values[4893] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4894] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4895] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4896] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4897] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4898] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4899] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4900] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4901] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4902] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4903] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4904] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4905] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4906] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4907] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4908] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4909] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4910] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4911] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4912] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4913] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4914] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4915] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4916] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4917] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4918] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4919] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4920] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4921] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4922] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4923] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4924] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4925] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4926] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4927] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4928] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4929] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4930] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4931] = Some(
                                    TermAction::Shift(ShiftTarget::new(149, false)),
                                );
                                values[4932] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4933] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4934] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4935] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4936] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4937] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4938] = Some(TermAction::Reduce(71));
                                values[4942] = Some(TermAction::Reduce(71));
                                values[4984] = Some(TermAction::Reduce(71));
                                values[4985] = Some(
                                    TermAction::Shift(ShiftTarget::new(151, false)),
                                );
                                values[4986] = Some(TermAction::Reduce(70));
                                values[4990] = Some(TermAction::Reduce(70));
                                values[5032] = Some(TermAction::Reduce(70));
                                values[5033] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5034] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5035] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5036] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5037] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5038] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5039] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5040] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5041] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5042] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5043] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5044] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5045] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5046] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5047] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5048] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5049] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5050] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5051] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5052] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5053] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5054] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5055] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5056] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5057] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5058] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5059] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5060] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5061] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5062] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5063] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5064] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5065] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5066] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5067] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5068] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5069] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5070] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5071] = Some(
                                    TermAction::Shift(ShiftTarget::new(153, false)),
                                );
                                values[5072] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5073] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5074] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5075] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5076] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5077] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5078] = Some(TermAction::Reduce(73));
                                values[5082] = Some(TermAction::Reduce(73));
                                values[5124] = Some(TermAction::Reduce(73));
                                values[5125] = Some(
                                    TermAction::Shift(ShiftTarget::new(155, false)),
                                );
                                values[5126] = Some(TermAction::Reduce(72));
                                values[5130] = Some(TermAction::Reduce(72));
                                values[5172] = Some(TermAction::Reduce(72));
                                values[5173] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5174] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5175] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5176] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5177] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5178] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5179] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5180] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5181] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5182] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5183] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5184] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5185] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5186] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5187] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5188] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5189] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5190] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5191] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5192] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5193] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5194] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5195] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5196] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5197] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5198] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5199] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5200] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5201] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5202] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5203] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5204] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5205] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5206] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5207] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5208] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5209] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5210] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5211] = Some(
                                    TermAction::Shift(ShiftTarget::new(157, false)),
                                );
                                values[5212] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5213] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5214] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5215] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5216] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5217] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5218] = Some(TermAction::Reduce(81));
                                values[5222] = Some(TermAction::Reduce(81));
                                values[5264] = Some(TermAction::Reduce(81));
                                values[5265] = Some(
                                    TermAction::Shift(ShiftTarget::new(159, false)),
                                );
                                values[5266] = Some(TermAction::Reduce(80));
                                values[5270] = Some(TermAction::Reduce(80));
                                values[5312] = Some(TermAction::Reduce(80));
                                values[5313] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5314] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5315] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5316] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5317] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5318] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5319] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5320] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5321] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5322] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5323] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5324] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5325] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5326] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5327] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5328] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5329] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5330] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5331] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5332] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5333] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5334] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5335] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5336] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5337] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5338] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5339] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5340] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5341] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5342] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5343] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5344] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5345] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5346] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5347] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5348] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5349] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5350] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5351] = Some(
                                    TermAction::Shift(ShiftTarget::new(161, false)),
                                );
                                values[5352] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5353] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5354] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5355] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5356] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5357] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5358] = Some(TermAction::Reduce(83));
                                values[5362] = Some(TermAction::Reduce(83));
                                values[5404] = Some(TermAction::Reduce(83));
                                values[5405] = Some(
                                    TermAction::Shift(ShiftTarget::new(163, false)),
                                );
                                values[5406] = Some(TermAction::Reduce(82));
                                values[5410] = Some(TermAction::Reduce(82));
                                values[5452] = Some(TermAction::Reduce(82));
                                values[5453] = Some(
                                    TermAction::Shift(ShiftTarget::new(165, false)),
                                );
                                values[5460] = Some(
                                    TermAction::Shift(ShiftTarget::new(166, true)),
                                );
                                values[5461] = Some(TermAction::Reduce(84));
                                values[5465] = Some(TermAction::Reduce(84));
                                values[5507] = Some(TermAction::Reduce(84));
                                values[5508] = Some(
                                    TermAction::Shift(ShiftTarget::new(167, false)),
                                );
                                values[5509] = Some(TermAction::Reduce(85));
                                values[5513] = Some(TermAction::Reduce(85));
                                values[5555] = Some(TermAction::Reduce(85));
                                values[5556] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, true)),
                                );
                                values[5567] = Some(
                                    TermAction::Shift(ShiftTarget::new(92, true)),
                                );
                                values[5569] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, true)),
                                );
                                values[5601] = Some(
                                    TermAction::Shift(ShiftTarget::new(169, true)),
                                );
                                values[5602] = Some(
                                    TermAction::Shift(ShiftTarget::new(170, false)),
                                );
                                values[5603] = Some(TermAction::Reduce(79));
                                values[5607] = Some(TermAction::Reduce(79));
                                values[5649] = Some(TermAction::Reduce(79));
                                values[5650] = Some(
                                    TermAction::Shift(ShiftTarget::new(172, false)),
                                );
                                values[5651] = Some(TermAction::Reduce(78));
                                values[5655] = Some(TermAction::Reduce(78));
                                values[5697] = Some(TermAction::Reduce(78));
                                values[5698] = Some(
                                    TermAction::Shift(ShiftTarget::new(174, true)),
                                );
                                values[5743] = Some(
                                    TermAction::Shift(ShiftTarget::new(176, true)),
                                );
                                values[5744] = Some(
                                    TermAction::Shift(ShiftTarget::new(175, false)),
                                );
                                values[5745] = Some(TermAction::Reduce(86));
                                values[5749] = Some(TermAction::Reduce(86));
                                values[5791] = Some(TermAction::Reduce(86));
                                values[5792] = Some(
                                    TermAction::Shift(ShiftTarget::new(177, false)),
                                );
                                values[5793] = Some(TermAction::Reduce(87));
                                values[5797] = Some(TermAction::Reduce(87));
                                values[5839] = Some(TermAction::Reduce(87));
                                values[5840] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5841] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5842] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5843] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5844] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5845] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5846] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5847] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5848] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5849] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5850] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5851] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5852] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5853] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5854] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5855] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5856] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5857] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5858] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5859] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5860] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5861] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5862] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5863] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5864] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5865] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5866] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5867] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5868] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5869] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5870] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5871] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5872] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5873] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5874] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5875] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5876] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5877] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5878] = Some(
                                    TermAction::Shift(ShiftTarget::new(179, false)),
                                );
                                values[5879] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5880] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5881] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5882] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5883] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5884] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[5885] = Some(TermAction::Reduce(89));
                                values[5889] = Some(TermAction::Reduce(89));
                                values[5931] = Some(TermAction::Reduce(89));
                                values[5932] = Some(
                                    TermAction::Shift(ShiftTarget::new(181, false)),
                                );
                                values[5933] = Some(TermAction::Reduce(88));
                                values[5937] = Some(TermAction::Reduce(88));
                                values[5979] = Some(TermAction::Reduce(88));
                                values[5980] = Some(
                                    TermAction::Shift(ShiftTarget::new(183, true)),
                                );
                                values[6025] = Some(
                                    TermAction::Shift(ShiftTarget::new(199, true)),
                                );
                                values[6026] = Some(
                                    TermAction::Shift(ShiftTarget::new(184, false)),
                                );
                                values[6047] = Some(
                                    TermAction::Shift(ShiftTarget::new(198, false)),
                                );
                                values[6048] = Some(
                                    TermAction::Shift(ShiftTarget::new(185, true)),
                                );
                                values[6055] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[6056] = Some(
                                    TermAction::Shift(ShiftTarget::new(186, false)),
                                );
                                values[6059] = Some(
                                    TermAction::Shift(ShiftTarget::new(187, true)),
                                );
                                values[6061] = Some(
                                    TermAction::Shift(ShiftTarget::new(190, true)),
                                );
                                values[6067] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[6093] = Some(
                                    TermAction::Shift(ShiftTarget::new(193, true)),
                                );
                                values[6094] = Some(TermAction::Reduce(56));
                                values[6095] = Some(TermAction::Reduce(57));
                                values[6096] = Some(TermAction::Reduce(58));
                                values[6122] = Some(
                                    TermAction::Shift(ShiftTarget::new(188, false)),
                                );
                                values[6123] = Some(
                                    TermAction::Shift(ShiftTarget::new(189, true)),
                                );
                                values[6124] = Some(TermAction::Reduce(61));
                                values[6125] = Some(TermAction::Reduce(59));
                                values[6151] = Some(
                                    TermAction::Shift(ShiftTarget::new(191, false)),
                                );
                                values[6152] = Some(
                                    TermAction::Shift(ShiftTarget::new(192, true)),
                                );
                                values[6153] = Some(TermAction::Reduce(60));
                                values[6154] = Some(TermAction::Reduce(94));
                                values[6158] = Some(TermAction::Reduce(94));
                                values[6200] = Some(TermAction::Reduce(94));
                                values[6201] = Some(TermAction::Reduce(62));
                                values[6202] = Some(TermAction::Reduce(93));
                                values[6206] = Some(TermAction::Reduce(93));
                                values[6248] = Some(TermAction::Reduce(93));
                                values[6249] = Some(TermAction::Reduce(92));
                                values[6253] = Some(TermAction::Reduce(92));
                                values[6295] = Some(TermAction::Reduce(92));
                                values[6296] = Some(
                                    TermAction::Shift(ShiftTarget::new(200, false)),
                                );
                                values[6297] = Some(TermAction::Reduce(95));
                                values[6301] = Some(TermAction::Reduce(95));
                                values[6343] = Some(TermAction::Reduce(95));
                                values[6344] = Some(
                                    TermAction::Shift(ShiftTarget::new(202, true)),
                                );
                                values[6389] = Some(
                                    TermAction::Shift(ShiftTarget::new(204, true)),
                                );
                                values[6390] = Some(
                                    TermAction::Shift(ShiftTarget::new(203, false)),
                                );
                                values[6391] = Some(TermAction::Reduce(90));
                                values[6395] = Some(TermAction::Reduce(90));
                                values[6437] = Some(TermAction::Reduce(90));
                                values[6438] = Some(
                                    TermAction::Shift(ShiftTarget::new(205, false)),
                                );
                                values[6439] = Some(TermAction::Reduce(91));
                                values[6443] = Some(TermAction::Reduce(91));
                                values[6485] = Some(TermAction::Reduce(91));
                                values[6486] = Some(
                                    TermAction::Shift(ShiftTarget::new(207, false)),
                                );
                                values[6487] = Some(TermAction::Reduce(97));
                                values[6491] = Some(TermAction::Reduce(97));
                                values[6533] = Some(TermAction::Reduce(97));
                                values[6534] = Some(TermAction::Reduce(98));
                                values[6538] = Some(TermAction::Reduce(98));
                                values[6580] = Some(TermAction::Reduce(98));
                                values[6581] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, true)),
                                );
                                values[6585] = Some(
                                    TermAction::Shift(ShiftTarget::new(111, false)),
                                );
                                values[6627] = Some(TermAction::Reduce(176));
                                values[6628] = Some(TermAction::Reduce(177));
                                values[6629] = Some(
                                    TermAction::Shift(ShiftTarget::new(212, true)),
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
                                (2063, 18, 28),
                                (2091, 18, 24),
                                (2115, 18, 1),
                                (2116, 18, 1),
                                (2117, 0, 46),
                                (2163, 18, 24),
                                (2187, 18, 1),
                                (2188, 0, 46),
                                (2234, 18, 1),
                                (2235, 0, 46),
                                (2281, 18, 1),
                                (2282, 0, 46),
                                (2328, 18, 1),
                                (2329, 0, 46),
                                (2375, 0, 46),
                                (2421, 0, 46),
                                (2467, 3, 43),
                                (2510, 0, 46),
                                (2556, 3, 43),
                                (2599, 0, 46),
                                (2645, 0, 46),
                                (2691, 0, 46),
                                (2737, 0, 46),
                                (2783, 3, 43),
                                (2826, 31, 15),
                                (2841, 0, 46),
                                (2887, 0, 46),
                                (2933, 0, 46),
                                (2979, 0, 46),
                                (3025, 3, 43),
                                (3068, 3, 43),
                                (3111, 10, 36),
                                (3147, 3, 43),
                                (3190, 3, 43),
                                (3233, 3, 43),
                                (3276, 3, 43),
                                (3319, 3, 43),
                                (3362, 3, 43),
                                (3405, 3, 43),
                                (3448, 3, 43),
                                (3491, 3, 43),
                                (3534, 3, 43),
                                (3577, 0, 47),
                                (3624, 38, 1),
                                (3625, 0, 47),
                                (3672, 3, 43),
                                (3715, 0, 46),
                                (3761, 38, 1),
                                (3762, 0, 47),
                                (3809, 0, 46),
                                (3855, 38, 1),
                                (3856, 0, 47),
                                (3903, 0, 39),
                                (3942, 0, 39),
                                (3981, 0, 39),
                                (4020, 38, 1),
                                (4021, 0, 47),
                                (4068, 0, 46),
                                (4114, 38, 1),
                                (4115, 0, 47),
                                (4162, 38, 1),
                                (4163, 0, 47),
                                (4210, 0, 46),
                                (4256, 0, 45),
                                (4301, 0, 47),
                                (4348, 0, 45),
                                (4393, 0, 45),
                                (4438, 0, 45),
                                (4483, 38, 1),
                                (4484, 0, 47),
                                (4531, 38, 1),
                                (4532, 0, 47),
                                (4579, 0, 46),
                                (4625, 16, 30),
                                (4655, 38, 1),
                                (4656, 0, 47),
                                (4703, 38, 1),
                                (4704, 0, 47),
                                (4751, 0, 46),
                                (4797, 38, 1),
                                (4798, 0, 47),
                                (4845, 38, 1),
                                (4846, 0, 47),
                                (4893, 0, 45),
                                (4938, 0, 47),
                                (4985, 38, 1),
                                (4986, 0, 47),
                                (5033, 0, 45),
                                (5078, 0, 47),
                                (5125, 38, 1),
                                (5126, 0, 47),
                                (5173, 0, 45),
                                (5218, 0, 47),
                                (5265, 38, 1),
                                (5266, 0, 47),
                                (5313, 0, 45),
                                (5358, 0, 47),
                                (5405, 38, 1),
                                (5406, 0, 47),
                                (5453, 38, 8),
                                (5461, 0, 47),
                                (5508, 38, 1),
                                (5509, 0, 47),
                                (5556, 0, 46),
                                (5602, 38, 1),
                                (5603, 0, 47),
                                (5650, 38, 1),
                                (5651, 0, 47),
                                (5698, 0, 46),
                                (5744, 38, 1),
                                (5745, 0, 47),
                                (5792, 38, 1),
                                (5793, 0, 47),
                                (5840, 0, 45),
                                (5885, 0, 47),
                                (5932, 38, 1),
                                (5933, 0, 47),
                                (5980, 0, 46),
                                (6026, 17, 22),
                                (6048, 0, 46),
                                (6094, 18, 1),
                                (6095, 18, 1),
                                (6096, 18, 27),
                                (6123, 11, 1),
                                (6124, 18, 1),
                                (6125, 18, 27),
                                (6152, 13, 1),
                                (6153, 18, 1),
                                (6154, 0, 0),
                                (6154, 0, 47),
                                (6201, 18, 1),
                                (6202, 0, 0),
                                (6202, 0, 47),
                                (6249, 0, 47),
                                (6296, 38, 1),
                                (6297, 0, 47),
                                (6344, 0, 46),
                                (6390, 38, 1),
                                (6391, 0, 47),
                                (6438, 38, 1),
                                (6439, 0, 47),
                                (6486, 38, 1),
                                (6487, 0, 47),
                                (6534, 0, 47),
                                (6581, 0, 47),
                                (6628, 46, 1),
                                (6629, 46, 1),
                                (6630, 0, 0),
                            ],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 282usize];
                                values[0] = Some(ShiftTarget::new(208, true));
                                values[12] = Some(ShiftTarget::new(209, false));
                                values[13] = Some(ShiftTarget::new(209, true));
                                values[14] = Some(ShiftTarget::new(211, true));
                                values[33] = Some(ShiftTarget::new(211, false));
                                values[34] = Some(ShiftTarget::new(4, true));
                                values[35] = Some(ShiftTarget::new(81, true));
                                values[36] = Some(ShiftTarget::new(110, true));
                                values[38] = Some(ShiftTarget::new(84, true));
                                values[40] = Some(ShiftTarget::new(39, true));
                                values[41] = Some(ShiftTarget::new(85, true));
                                values[48] = Some(ShiftTarget::new(86, true));
                                values[49] = Some(ShiftTarget::new(88, true));
                                values[50] = Some(ShiftTarget::new(39, true));
                                values[51] = Some(ShiftTarget::new(80, true));
                                values[52] = Some(ShiftTarget::new(39, true));
                                values[53] = Some(ShiftTarget::new(40, true));
                                values[54] = Some(ShiftTarget::new(39, true));
                                values[55] = Some(ShiftTarget::new(44, true));
                                values[69] = Some(ShiftTarget::new(56, true));
                                values[70] = Some(ShiftTarget::new(58, true));
                                values[71] = Some(ShiftTarget::new(59, true));
                                values[72] = Some(ShiftTarget::new(62, true));
                                values[73] = Some(ShiftTarget::new(19, true));
                                values[74] = Some(ShiftTarget::new(34, true));
                                values[88] = Some(ShiftTarget::new(35, true));
                                values[89] = Some(ShiftTarget::new(37, true));
                                values[90] = Some(ShiftTarget::new(36, true));
                                values[91] = Some(ShiftTarget::new(39, true));
                                values[92] = Some(ShiftTarget::new(64, true));
                                values[93] = Some(ShiftTarget::new(39, true));
                                values[94] = Some(ShiftTarget::new(55, true));
                                values[95] = Some(ShiftTarget::new(39, true));
                                values[96] = Some(ShiftTarget::new(57, true));
                                values[97] = Some(ShiftTarget::new(39, true));
                                values[98] = Some(ShiftTarget::new(44, true));
                                values[112] = Some(ShiftTarget::new(56, true));
                                values[113] = Some(ShiftTarget::new(61, true));
                                values[114] = Some(ShiftTarget::new(77, true));
                                values[115] = Some(ShiftTarget::new(68, true));
                                values[116] = Some(ShiftTarget::new(71, true));
                                values[117] = Some(ShiftTarget::new(83, true));
                                values[119] = Some(ShiftTarget::new(84, true));
                                values[121] = Some(ShiftTarget::new(39, true));
                                values[122] = Some(ShiftTarget::new(85, true));
                                values[129] = Some(ShiftTarget::new(86, true));
                                values[130] = Some(ShiftTarget::new(88, true));
                                values[131] = Some(ShiftTarget::new(87, true));
                                values[133] = Some(ShiftTarget::new(39, true));
                                values[134] = Some(ShiftTarget::new(85, true));
                                values[135] = Some(ShiftTarget::new(100, true));
                                values[148] = Some(ShiftTarget::new(101, true));
                                values[149] = Some(ShiftTarget::new(103, true));
                                values[150] = Some(ShiftTarget::new(95, true));
                                values[151] = Some(ShiftTarget::new(102, true));
                                values[152] = Some(ShiftTarget::new(106, true));
                                values[153] = Some(ShiftTarget::new(117, true));
                                values[174] = Some(ShiftTarget::new(118, true));
                                values[175] = Some(ShiftTarget::new(120, true));
                                values[176] = Some(ShiftTarget::new(119, true));
                                values[177] = Some(ShiftTarget::new(117, true));
                                values[198] = Some(ShiftTarget::new(118, true));
                                values[199] = Some(ShiftTarget::new(125, true));
                                values[200] = Some(ShiftTarget::new(130, true));
                                values[201] = Some(ShiftTarget::new(131, true));
                                values[202] = Some(ShiftTarget::new(133, true));
                                values[203] = Some(ShiftTarget::new(132, true));
                                values[204] = Some(ShiftTarget::new(139, true));
                                values[205] = Some(ShiftTarget::new(130, true));
                                values[206] = Some(ShiftTarget::new(131, true));
                                values[207] = Some(ShiftTarget::new(150, true));
                                values[208] = Some(ShiftTarget::new(130, true));
                                values[209] = Some(ShiftTarget::new(131, true));
                                values[210] = Some(ShiftTarget::new(154, true));
                                values[211] = Some(ShiftTarget::new(130, true));
                                values[212] = Some(ShiftTarget::new(131, true));
                                values[213] = Some(ShiftTarget::new(158, true));
                                values[214] = Some(ShiftTarget::new(130, true));
                                values[215] = Some(ShiftTarget::new(131, true));
                                values[216] = Some(ShiftTarget::new(162, true));
                                values[217] = Some(ShiftTarget::new(117, true));
                                values[238] = Some(ShiftTarget::new(118, true));
                                values[239] = Some(ShiftTarget::new(171, true));
                                values[240] = Some(ShiftTarget::new(130, true));
                                values[241] = Some(ShiftTarget::new(131, true));
                                values[242] = Some(ShiftTarget::new(180, true));
                                values[243] = Some(ShiftTarget::new(195, true));
                                values[247] = Some(ShiftTarget::new(196, true));
                                values[248] = Some(ShiftTarget::new(208, true));
                                values[260] = Some(ShiftTarget::new(209, false));
                                values[261] = Some(ShiftTarget::new(209, true));
                                values[281] = Some(ShiftTarget::new(210, true));
                                values
                            },
                            spans: &[
                                (0, 0, 0),
                                (0, 0, 34),
                                (34, 1, 1),
                                (35, 0, 0),
                                (35, 0, 0),
                                (35, 2, 15),
                                (50, 0, 0),
                                (50, 7, 2),
                                (52, 0, 0),
                                (52, 0, 0),
                                (52, 0, 0),
                                (52, 7, 2),
                                (54, 0, 0),
                                (54, 0, 0),
                                (54, 0, 0),
                                (54, 0, 0),
                                (54, 7, 19),
                                (73, 19, 1),
                                (74, 0, 0),
                                (74, 6, 16),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 0, 0),
                                (90, 6, 1),
                                (91, 0, 0),
                                (91, 0, 0),
                                (91, 0, 0),
                                (91, 0, 0),
                                (91, 0, 0),
                                (91, 7, 2),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 0, 0),
                                (93, 7, 2),
                                (95, 0, 0),
                                (95, 7, 2),
                                (97, 0, 0),
                                (97, 0, 0),
                                (97, 0, 0),
                                (97, 7, 17),
                                (114, 0, 0),
                                (114, 0, 0),
                                (114, 0, 0),
                                (114, 26, 1),
                                (115, 0, 0),
                                (115, 27, 1),
                                (116, 0, 0),
                                (116, 0, 0),
                                (116, 0, 0),
                                (116, 27, 1),
                                (117, 0, 0),
                                (117, 0, 0),
                                (117, 0, 0),
                                (117, 0, 0),
                                (117, 0, 0),
                                (117, 0, 0),
                                (117, 0, 0),
                                (117, 0, 0),
                                (117, 0, 0),
                                (117, 0, 0),
                                (117, 0, 0),
                                (117, 3, 14),
                                (131, 0, 0),
                                (131, 0, 0),
                                (131, 0, 0),
                                (131, 5, 4),
                                (135, 0, 0),
                                (135, 4, 15),
                                (150, 0, 0),
                                (150, 10, 1),
                                (151, 0, 0),
                                (151, 0, 0),
                                (151, 0, 0),
                                (151, 0, 0),
                                (151, 0, 0),
                                (151, 0, 0),
                                (151, 0, 0),
                                (151, 0, 0),
                                (151, 0, 0),
                                (151, 0, 0),
                                (151, 4, 1),
                                (152, 0, 0),
                                (152, 9, 1),
                                (153, 0, 0),
                                (153, 0, 0),
                                (153, 0, 0),
                                (153, 0, 0),
                                (153, 0, 0),
                                (153, 0, 0),
                                (153, 0, 0),
                                (153, 0, 0),
                                (153, 0, 0),
                                (153, 0, 0),
                                (153, 10, 23),
                                (176, 0, 0),
                                (176, 0, 0),
                                (176, 0, 0),
                                (176, 10, 1),
                                (177, 0, 0),
                                (177, 0, 0),
                                (177, 0, 0),
                                (177, 10, 23),
                                (200, 0, 0),
                                (200, 0, 0),
                                (200, 0, 0),
                                (200, 0, 0),
                                (200, 0, 0),
                                (200, 28, 3),
                                (203, 0, 0),
                                (203, 0, 0),
                                (203, 28, 1),
                                (204, 0, 0),
                                (204, 0, 0),
                                (204, 0, 0),
                                (204, 0, 0),
                                (204, 0, 0),
                                (204, 0, 0),
                                (204, 9, 1),
                                (205, 0, 0),
                                (205, 0, 0),
                                (205, 0, 0),
                                (205, 0, 0),
                                (205, 0, 0),
                                (205, 0, 0),
                                (205, 0, 0),
                                (205, 0, 0),
                                (205, 0, 0),
                                (205, 28, 3),
                                (208, 0, 0),
                                (208, 0, 0),
                                (208, 0, 0),
                                (208, 28, 3),
                                (211, 0, 0),
                                (211, 0, 0),
                                (211, 0, 0),
                                (211, 28, 3),
                                (214, 0, 0),
                                (214, 0, 0),
                                (214, 0, 0),
                                (214, 28, 3),
                                (217, 0, 0),
                                (217, 0, 0),
                                (217, 0, 0),
                                (217, 0, 0),
                                (217, 0, 0),
                                (217, 0, 0),
                                (217, 0, 0),
                                (217, 10, 23),
                                (240, 0, 0),
                                (240, 0, 0),
                                (240, 0, 0),
                                (240, 0, 0),
                                (240, 0, 0),
                                (240, 0, 0),
                                (240, 0, 0),
                                (240, 0, 0),
                                (240, 0, 0),
                                (240, 28, 3),
                                (243, 0, 0),
                                (243, 0, 0),
                                (243, 0, 0),
                                (243, 0, 0),
                                (243, 0, 0),
                                (243, 7, 5),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 0),
                                (248, 0, 34),
                                (282, 0, 0),
                                (282, 0, 0),
                                (282, 0, 0),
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
        (5, 1, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (2, 1, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (5, 1, 0)
    }
}

// ==============================Generated Codes End===============================
