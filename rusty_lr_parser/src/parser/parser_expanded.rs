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

# of terminal classes: 44
# of states: 209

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
28: Pattern -> Pattern plus
29: Pattern -> Pattern plus question
30: Pattern -> Pattern star
31: Pattern -> Pattern star question
32: Pattern -> Pattern question
33: Pattern -> Pattern question question
34: Pattern -> Pattern exclamation
35: Pattern -> TerminalSet
36: Pattern -> lparen $sep(Pattern*, pipe, +) rparen
37: Pattern -> lparen error rparen
38: Pattern -> byte_literal
39: Pattern -> byte_str_literal
40: Pattern -> char_literal
41: Pattern -> str_literal
42: Pattern -> Pattern minus Pattern
43: Pattern -> dollar ident lparen Pattern comma Pattern comma? rparen
44: Pattern -> dollar ident lparen Pattern comma Pattern comma plus question? rparen
45: Pattern -> dollar ident lparen Pattern comma Pattern comma star question? rparen
46: Pattern -> dollar ident lparen Pattern comma Pattern error rparen
47: Pattern -> dollar ident lparen Pattern comma Pattern comma error rparen
48: Action -> bracegroup
49: Action -> error
50: Action ->
51: IdentOrLiteral -> ident
52: IdentOrLiteral -> byte_literal
53: IdentOrLiteral -> char_literal
54: AllowTarget -> ident
55: AllowTarget -> dollar
56: AllowTarget -> byte_literal
57: AllowTarget -> char_literal
58: AllowTarget -> char_literal minus char_literal
59: AllowTarget -> byte_literal minus byte_literal
60: AllowTarget -> TerminalSet
61: Directive -> percent token ident [^semicolon]+ semicolon
62: Directive -> percent token ident semicolon
63: Directive -> percent token error semicolon
64: Directive -> percent merge ident Action semicolon
65: Directive -> percent merge error semicolon
66: Directive -> percent start ident semicolon
67: Directive -> percent start error semicolon
68: Directive -> percent tokentype [^semicolon]+ semicolon
69: Directive -> percent tokentype semicolon
70: Directive -> percent userdata [^semicolon]+ semicolon
71: Directive -> percent userdata semicolon
72: Directive -> percent left IdentOrLiteral+ semicolon
73: Directive -> percent left error semicolon
74: Directive -> percent right IdentOrLiteral+ semicolon
75: Directive -> percent right error semicolon
76: Directive -> percent precedence IdentOrLiteral+ semicolon
77: Directive -> percent precedence error semicolon
78: Directive -> percent errortype [^semicolon]+ semicolon
79: Directive -> percent errortype semicolon
80: Directive -> percent moduleprefix [^semicolon]+ semicolon
81: Directive -> percent moduleprefix semicolon
82: Directive -> percent lalr semicolon
83: Directive -> percent lalr error semicolon
84: Directive -> percent optimize ident semicolon
85: Directive -> percent optimize error semicolon
86: Directive -> percent location [^semicolon]+ semicolon
87: Directive -> percent location semicolon
88: Directive -> percent deny ident semicolon
89: Directive -> percent deny error semicolon
90: Directive -> percent allow ident semicolon
91: Directive -> percent allow ident lparen AllowTarget rparen semicolon
92: Directive -> percent allow ident lparen error rparen semicolon
93: Directive -> percent allow error semicolon
94: Directive -> percent error semicolon
95: GrammarLine -> Rule
96: GrammarLine -> Directive
97: Grammar -> GrammarLine+
98: MappedSymbol+ -> MappedSymbol
99: MappedSymbol+ -> MappedSymbol+ MappedSymbol
100: MappedSymbol* -> MappedSymbol+
101: MappedSymbol* ->
102: PrecDef+ -> PrecDef
103: PrecDef+ -> PrecDef+ PrecDef
104: PrecDef* -> PrecDef+
105: PrecDef* ->
106: caret? -> caret
107: caret? ->
108: TerminalSetItem+ -> TerminalSetItem
109: TerminalSetItem+ -> TerminalSetItem+ TerminalSetItem
110: TerminalSetItem* -> TerminalSetItem+
111: TerminalSetItem* ->
112: Pattern+ -> Pattern
113: Pattern+ -> Pattern+ Pattern
114: Pattern* -> Pattern+
115: Pattern* ->
116: $sep(Pattern*, pipe, +) -> Pattern*
117: $sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +) pipe Pattern*
118: $sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +)
119: comma? -> comma
120: comma? ->
121: question? -> question
122: question? ->
123: [^semicolon] -> ident
124: [^semicolon] -> colon
125: [^semicolon] -> pipe
126: [^semicolon] -> percent
127: [^semicolon] -> equal
128: [^semicolon] -> plus
129: [^semicolon] -> star
130: [^semicolon] -> question
131: [^semicolon] -> caret
132: [^semicolon] -> minus
133: [^semicolon] -> exclamation
134: [^semicolon] -> dot
135: [^semicolon] -> dollar
136: [^semicolon] -> comma
137: [^semicolon] -> int_literal
138: [^semicolon] -> byte_literal
139: [^semicolon] -> byte_str_literal
140: [^semicolon] -> char_literal
141: [^semicolon] -> str_literal
142: [^semicolon] -> [other_literal, <Others>]
143: [^semicolon] -> parengroup
144: [^semicolon] -> bracegroup
145: [^semicolon] -> lparen
146: [^semicolon] -> rparen
147: [^semicolon] -> lbracket
148: [^semicolon] -> rbracket
149: [^semicolon] -> left
150: [^semicolon] -> right
151: [^semicolon] -> token
152: [^semicolon] -> merge
153: [^semicolon] -> start
154: [^semicolon] -> tokentype
155: [^semicolon] -> userdata
156: [^semicolon] -> errortype
157: [^semicolon] -> moduleprefix
158: [^semicolon] -> lalr
159: [^semicolon] -> prec
160: [^semicolon] -> precedence
161: [^semicolon] -> optimize
162: [^semicolon] -> dprec
163: [^semicolon] -> location
164: [^semicolon] -> allow
165: [^semicolon] -> deny
166: [^semicolon]+ -> [^semicolon]
167: [^semicolon]+ -> [^semicolon]+ [^semicolon]
168: [^semicolon]+ -> [^semicolon]+
169: IdentOrLiteral+ -> IdentOrLiteral
170: IdentOrLiteral+ -> IdentOrLiteral+ IdentOrLiteral
171: IdentOrLiteral+ -> IdentOrLiteral+
172: GrammarLine+ -> GrammarLine
173: GrammarLine+ -> GrammarLine GrammarLine+
174: Augmented -> VirtualStart(0) Grammar eof

*/
// =============================Generated Codes Begin==============================
///Alias of [`GrammarDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type GrammarContext = GrammarDfsContext;
#[allow(non_camel_case_types, dead_code)]
pub type GrammarDfsContext = ::rusty_lr_core::parser::nondeterministic::DfsContext<
    Parser,
    Data,
    GrammarExtracter,
    u8,
    1usize,
    { <Data as ::rusty_lr_core::parser::semantic_value::SemanticValue>::HAS_LIST_FOLDS as usize },
>;
#[allow(non_camel_case_types, dead_code)]
pub type Rule = ::rusty_lr_core::production::Production<TerminalClasses, NonTerminals>;
#[allow(non_camel_case_types, dead_code)]
pub type Tables =
    ::rusty_lr_core::parser::table::SparseFlatTables<TerminalClasses, NonTerminals, u8, u8>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr_core::parser::nondeterministic::ParseError<
    Lexed,
    Location,
    ::rusty_lr_core::DefaultReduceActionError,
    GrammarArgs,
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
    std::cmp::Ord,
)]
#[repr(u8)]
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
    minus,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 47usize,
            "Terminal class index {} is out of bounds (max {})",
            value,
            47usize
        );
        unsafe { ::std::mem::transmute(value as u8) }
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
impl std::fmt::Display for TerminalClasses {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr_core::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for TerminalClasses {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr_core::parser::terminalclass::TerminalClass;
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
    std::cmp::Ord,
)]
#[repr(u8)]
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
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 35usize,
            "Non-terminal index {} is out of bounds (max {})",
            value,
            35usize
        );
        unsafe { ::std::mem::transmute(value as u8) }
    }
}
impl std::fmt::Display for NonTerminals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr_core::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for NonTerminals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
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
pub type Data = __RustyLRData<
    Lexed,
    ::std::boxed::Box<RuleDefArgs>,
    Option<Group>,
    Vec<RuleLineArgs>,
    ::std::boxed::Box<RuleLineArgs>,
    ::std::boxed::Box<PrecDPrecArgs>,
    ::std::boxed::Box<(Option<Located<String>>, PatternArgs)>,
    TerminalSetItem,
    TerminalSet,
    PatternArgs,
    IdentOrLiteral,
    AllowTarget,
    Vec<(Option<Located<String>>, PatternArgs)>,
    Vec<PrecDPrecArgs>,
    Option<Lexed>,
    Vec<TerminalSetItem>,
    Vec<PatternArgs>,
    Vec<Vec<PatternArgs>>,
    Vec<Lexed>,
    Vec<IdentOrLiteral>,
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
impl ::rusty_lr_core::parser::semantic_value::StartExtractor<Data> for GrammarExtracter {
    type StartType = ();
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: Data) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            Data::Empty => Some(()),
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
    fn custom_reduce_action_0(
        mut t: Vec<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<TokenStream, ::rusty_lr_core::DefaultReduceActionError> {
        Ok({
            let mut tokens = TokenStream::new();
            for token in t.into_iter() {
                token.append_to_stream(&mut tokens);
            }
            tokens
        })
    }
    ///Rule -> ident RuleType colon RuleLines semicolon
    #[inline]
    fn reduce_Rule_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_colon = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.pop();
        let mut RuleLines = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut RuleType = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Rule -> ident RuleType colon RuleLines error semicolon
    #[inline]
    fn reduce_Rule_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_colon = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut RuleLines = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut RuleType = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///RuleType -> parengroup
    #[inline]
    fn reduce_RuleType_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut parengroup = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::ParenGroup(parengroup) = parengroup else {
                unreachable!("RuleType - Group");
            };
            Some(parengroup)
        };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///RuleType ->
    #[inline]
    fn reduce_RuleType_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = { None };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///RuleLines -> RuleLines pipe RuleLine
    #[inline]
    fn reduce_RuleLines_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_pipe = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut RuleLine = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut RuleLines = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            RuleLine.separator_location = __rustylr_location_pipe;
            RuleLines.push(RuleLine);
            RuleLines
        };
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///RuleLines -> RuleLine
    #[inline]
    fn reduce_RuleLines_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut RuleLine = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => *val,
            _ => unreachable!(),
        };
        let __res = { vec![RuleLine] };
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///RuleLine -> MappedSymbol* PrecDef* Action
    #[inline]
    fn reduce_RuleLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant13(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant12(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut Action = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let mut PrecDef = match __data_stack.pop().unwrap() {
            Data::__variant13(val) => val,
            _ => unreachable!(),
        };
        let mut MappedSymbol = match __data_stack.pop().unwrap() {
            Data::__variant12(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            RuleLineArgs {
                tokens: MappedSymbol,
                reduce_action: Action.map(|action| action.to_token_stream()),
                separator_location: Location::default(),
                precs: PrecDef,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant4(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PrecDef -> percent prec IdentOrLiteral
    #[inline]
    fn reduce_PrecDef_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant10(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut IdentOrLiteral = match __data_stack.pop().unwrap() {
            Data::__variant10(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { PrecDPrecArgs::Prec(IdentOrLiteral) };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PrecDef -> percent prec error
    #[inline]
    fn reduce_PrecDef_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected <ident> to token or <literal>".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                        .to_string(),
                    location: __rustylr_location_error,
                });
            PrecDPrecArgs::None
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PrecDef -> percent dprec int_literal
    #[inline]
    fn reduce_PrecDef_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_int_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut int_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            let Lexed::IntLiteral(i) = int_literal else {
                unreachable!("PrecDPrecArgs-DPrec");
            };
            PrecDPrecArgs::DPrec(Located::new(i, __rustylr_location_int_literal))
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PrecDef -> percent dprec error
    #[inline]
    fn reduce_PrecDef_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected integer literal".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#rule-priority"
                        .to_string(),
                    location: __rustylr_location_error,
                });
            PrecDPrecArgs::None
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PrecDef -> percent error
    #[inline]
    fn reduce_PrecDef_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected %prec or %dprec".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                        .to_string(),
                    location: __rustylr_location_error,
                });
            PrecDPrecArgs::None
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MappedSymbol -> Pattern
    #[inline]
    fn reduce_MappedSymbol_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant9(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut Pattern = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = { (None, Pattern) };
        if __push_data {
            __data_stack.push(Self::__variant6(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MappedSymbol -> ident equal Pattern
    #[inline]
    fn reduce_MappedSymbol_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant9(_)))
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
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut Pattern = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::Ident(ident) = ident else {
                unreachable!("Token-Ident");
            };
            (Some(Located::new(ident.to_string(), __rustylr_location_ident)), Pattern)
        };
        if __push_data {
            __data_stack.push(Self::__variant6(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MappedSymbol -> ident equal error
    #[inline]
    fn reduce_MappedSymbol_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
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
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant6(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem -> ident
    #[inline]
    fn reduce_TerminalSetItem_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::Ident(ident) = ident else {
                unreachable!("TerminalSetItem-Range1");
            };
            TerminalSetItem::Terminal(
                Located::new(ident.to_string(), __rustylr_location_ident),
            )
        };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem -> ident minus ident
    #[inline]
    fn reduce_TerminalSetItem_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut first = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem -> ident minus error
    #[inline]
    fn reduce_TerminalSetItem_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected ident for terminal set".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                        .to_string(),
                    location: __rustylr_location_error,
                });
            TerminalSetItem::Terminal(Default::default())
        };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem -> char_literal
    #[inline]
    fn reduce_TerminalSetItem_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_char_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut char_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::CharLiteral(ch) = char_literal else {
                unreachable!("TerminalSetItem-CharLiteral1");
            };
            TerminalSetItem::Char(
                Located::new(ch.value(), __rustylr_location_char_literal),
            )
        };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem -> char_literal minus char_literal
    #[inline]
    fn reduce_TerminalSetItem_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut first = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem -> char_literal minus error
    #[inline]
    fn reduce_TerminalSetItem_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected char literal for terminal set".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                        .to_string(),
                    location: __rustylr_location_error,
                });
            TerminalSetItem::Terminal(Default::default())
        };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem -> byte_literal
    #[inline]
    fn reduce_TerminalSetItem_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_byte_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut byte_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::ByteLiteral(b) = byte_literal else {
                unreachable!("TerminalSetItem-ByteLiteral1");
            };
            TerminalSetItem::Byte(
                Located::new(b.value(), __rustylr_location_byte_literal),
            )
        };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem -> byte_literal minus byte_literal
    #[inline]
    fn reduce_TerminalSetItem_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut first = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem -> byte_literal minus error
    #[inline]
    fn reduce_TerminalSetItem_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected byte literal for terminal set".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                        .to_string(),
                    location: __rustylr_location_error,
                });
            TerminalSetItem::Terminal(Default::default())
        };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSet -> lbracket caret? TerminalSetItem* rbracket
    #[inline]
    fn reduce_TerminalSet_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant15(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant14(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_rbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_lbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.pop();
        let mut TerminalSetItem = match __data_stack.pop().unwrap() {
            Data::__variant15(val) => val,
            _ => unreachable!(),
        };
        let mut caret = match __data_stack.pop().unwrap() {
            Data::__variant14(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            TerminalSet {
                negate: caret.is_some(),
                items: TerminalSetItem,
                open_location: __rustylr_location_lbracket,
                close_location: __rustylr_location_rbracket,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSet -> lbracket caret? error rbracket
    #[inline]
    fn reduce_TerminalSet_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
                Data::__variant14(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_rbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_lbracket = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut caret = match __data_stack.pop().unwrap() {
            Data::__variant14(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSet -> dot
    #[inline]
    fn reduce_TerminalSet_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_dot = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.pop();
        let __res = {
            let span = __rustylr_location_dot;
            TerminalSet {
                negate: true,
                items: vec![],
                open_location: span.clone(),
                close_location: span,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> ident
    #[inline]
    fn reduce_Pattern_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::Ident(ident) = ident else {
                unreachable!("Pattern-Ident");
            };
            PatternArgs::Ident(Located::new(ident.to_string(), __rustylr_location_ident))
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> Pattern plus
    #[inline]
    fn reduce_Pattern_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
        let mut __rustylr_location_plus = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut plus = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let mut Pattern = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::Plus(plus) = plus else {
                unreachable!("Pattern-Plus");
            };
            PatternArgs::Plus {
                base: Box::new(Pattern),
                lazy: false,
                op_location: __rustylr_location_plus,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> Pattern plus question
    #[inline]
    fn reduce_Pattern_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant9(_)))
            );
        }
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_plus = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut Pattern = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            PatternArgs::Plus {
                base: Box::new(Pattern),
                lazy: true,
                op_location: __rustylr_location_plus.merge(&__rustylr_location_question),
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> Pattern star
    #[inline]
    fn reduce_Pattern_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant9(_)))
            );
        }
        let mut __rustylr_location_star = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut Pattern = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            PatternArgs::Star {
                base: Box::new(Pattern),
                lazy: false,
                op_location: __rustylr_location_star,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> Pattern star question
    #[inline]
    fn reduce_Pattern_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant9(_)))
            );
        }
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_star = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut Pattern = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            PatternArgs::Star {
                base: Box::new(Pattern),
                lazy: true,
                op_location: __rustylr_location_star.merge(&__rustylr_location_question),
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> Pattern question
    #[inline]
    fn reduce_Pattern_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant9(_)))
            );
        }
        let mut __rustylr_location_question = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut Pattern = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            PatternArgs::Question {
                base: Box::new(Pattern),
                lazy: false,
                op_location: __rustylr_location_question,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> Pattern question question
    #[inline]
    fn reduce_Pattern_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant9(_)))
            );
        }
        let mut __rustylr_location_q2 = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut __rustylr_location_q1 = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut Pattern = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            PatternArgs::Question {
                base: Box::new(Pattern),
                lazy: true,
                op_location: __rustylr_location_q1.merge(&__rustylr_location_q2),
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> Pattern exclamation
    #[inline]
    fn reduce_Pattern_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant9(_)))
            );
        }
        let mut __rustylr_location_exclamation = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut Pattern = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            PatternArgs::Exclamation {
                base: Box::new(Pattern),
                op_location: __rustylr_location_exclamation,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> TerminalSet
    #[inline]
    fn reduce_Pattern_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant8(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut TerminalSet = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        let __res = { PatternArgs::TerminalSet(TerminalSet) };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> lparen $sep(Pattern*, pipe, +) rparen
    #[inline]
    fn reduce_Pattern_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant17(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_rparen = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_lparen = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.pop();
        let mut Pattern = match __data_stack.pop().unwrap() {
            Data::__variant17(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            PatternArgs::Group {
                alternatives: Pattern,
                open_location: __rustylr_location_lparen,
                close_location: __rustylr_location_rparen,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> lparen error rparen
    #[inline]
    fn reduce_Pattern_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = {
            data.error_recovered
                .push(RecoveredError {
                    message: "syntax error when parsing GROUP".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#patterns"
                        .to_string(),
                    location: __rustylr_location_error,
                });
            PatternArgs::Ident(Default::default())
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> byte_literal
    #[inline]
    fn reduce_Pattern_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_byte_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut byte_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::ByteLiteral(b) = byte_literal else {
                unreachable!("Pattern-ByteLiteral");
            };
            PatternArgs::Byte(Located::new(b.value(), __rustylr_location_byte_literal))
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> byte_str_literal
    #[inline]
    fn reduce_Pattern_12(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_byte_str_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut byte_str_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::ByteStrLiteral(b) = byte_str_literal else {
                unreachable!("Pattern-ByteStringLiteral");
            };
            PatternArgs::ByteString(
                Located::new(b.value(), __rustylr_location_byte_str_literal),
            )
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> char_literal
    #[inline]
    fn reduce_Pattern_13(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_char_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut char_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::CharLiteral(c) = char_literal else {
                unreachable!("Pattern-CharLiteral");
            };
            PatternArgs::Char(Located::new(c.value(), __rustylr_location_char_literal))
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> str_literal
    #[inline]
    fn reduce_Pattern_14(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_str_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut str_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::StrLiteral(s) = str_literal else {
                unreachable!("Pattern-StringLiteral");
            };
            PatternArgs::String(Located::new(s.value(), __rustylr_location_str_literal))
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> Pattern minus Pattern
    #[inline]
    fn reduce_Pattern_15(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant9(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut p2 = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut p1 = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            PatternArgs::Minus {
                base: Box::new(p1),
                exclude: Box::new(p2),
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> dollar ident lparen Pattern comma Pattern comma? rparen
    #[inline]
    fn reduce_Pattern_16(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut del = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> dollar ident lparen Pattern comma Pattern comma plus question? rparen
    #[inline]
    fn reduce_Pattern_17(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant14(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 9usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 8);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut question = match __data_stack.pop().unwrap() {
            Data::__variant14(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut del = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> dollar ident lparen Pattern comma Pattern comma star question? rparen
    #[inline]
    fn reduce_Pattern_18(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant14(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 9usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 8);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut question = match __data_stack.pop().unwrap() {
            Data::__variant14(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut del = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> dollar ident lparen Pattern comma Pattern error rparen
    #[inline]
    fn reduce_Pattern_19(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut del = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> dollar ident lparen Pattern comma Pattern comma error rparen
    #[inline]
    fn reduce_Pattern_20(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let mut del = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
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
                    message: "Expected '+', '+?', '*', or '*?' repetition".to_string(),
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
        };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Action -> bracegroup
    #[inline]
    fn reduce_Action_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut bracegroup = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::BraceGroup(bracegroup) = bracegroup else {
                unreachable!("Action0");
            };
            Some(bracegroup)
        };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Action -> error
    #[inline]
    fn reduce_Action_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.pop();
        let __res = {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected reduce action block or rule terminator"
                        .to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#reduceaction-optional"
                        .to_string(),
                    location: __rustylr_location_error,
                });
            None
        };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Action ->
    #[inline]
    fn reduce_Action_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = { None };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///IdentOrLiteral -> ident
    #[inline]
    fn reduce_IdentOrLiteral_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::Ident(ident) = ident else {
                unreachable!("IdentOrLiteral-Ident");
            };
            IdentOrLiteral::Ident(
                Located::new(ident.to_string(), __rustylr_location_ident),
            )
        };
        if __push_data {
            __data_stack.push(Self::__variant10(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///IdentOrLiteral -> byte_literal
    #[inline]
    fn reduce_IdentOrLiteral_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_byte_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut byte_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::ByteLiteral(b) = byte_literal else {
                unreachable!("IdentOrLiteral-ByteLiteral");
            };
            IdentOrLiteral::Byte(
                Located::new(b.value(), __rustylr_location_byte_literal),
            )
        };
        if __push_data {
            __data_stack.push(Self::__variant10(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///IdentOrLiteral -> char_literal
    #[inline]
    fn reduce_IdentOrLiteral_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_char_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut char_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::CharLiteral(c) = char_literal else {
                unreachable!("IdentOrLiteral-CharLiteral");
            };
            IdentOrLiteral::Char(
                Located::new(c.value(), __rustylr_location_char_literal),
            )
        };
        if __push_data {
            __data_stack.push(Self::__variant10(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///AllowTarget -> ident
    #[inline]
    fn reduce_AllowTarget_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::Ident(ident) = ident else {
                unreachable!("AllowTarget-Ident");
            };
            AllowTarget::Ident(Located::new(ident.to_string(), __rustylr_location_ident))
        };
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///AllowTarget -> dollar
    #[inline]
    fn reduce_AllowTarget_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        let mut __rustylr_location_dollar = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        __data_stack.pop();
        let __res = {
            AllowTarget::Ident(Located::new("$".to_string(), __rustylr_location_dollar))
        };
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///AllowTarget -> byte_literal
    #[inline]
    fn reduce_AllowTarget_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_byte_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut byte_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::ByteLiteral(b) = byte_literal else {
                unreachable!("AllowTarget-ByteLiteral");
            };
            AllowTarget::Byte(Located::new(b.value(), __rustylr_location_byte_literal))
        };
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///AllowTarget -> char_literal
    #[inline]
    fn reduce_AllowTarget_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        let mut __rustylr_location_char_literal = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut char_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Lexed::CharLiteral(c) = char_literal else {
                unreachable!("AllowTarget-CharLiteral");
            };
            AllowTarget::Char(Located::new(c.value(), __rustylr_location_char_literal))
        };
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///AllowTarget -> char_literal minus char_literal
    #[inline]
    fn reduce_AllowTarget_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut first = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///AllowTarget -> byte_literal minus byte_literal
    #[inline]
    fn reduce_AllowTarget_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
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
        let mut __rustylr_location_last = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_first = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        let mut last = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut first = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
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
        };
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///AllowTarget -> TerminalSet
    #[inline]
    fn reduce_AllowTarget_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant8(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut TerminalSet = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        let __res = { AllowTarget::TerminalSet(TerminalSet) };
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Directive -> percent token ident [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant18(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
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
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut __rustylr_data_3 = match __data_stack.pop().unwrap() {
            Data::__variant18(val) => val,
            _ => unreachable!(),
        };
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_3 = Self::custom_reduce_action_0(
            __rustylr_data_3,
            data,
            __rustylr_location0,
        )?;
        let mut RustCode = __rustylr_data_3;
        {
            let Lexed::Ident(ident) = ident else {
                unreachable!("TokenDef-Ident");
            };
            data.terminals
                .push((
                    Located::new(ident.to_string(), __rustylr_location_ident),
                    RustCode,
                ));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent token ident semicolon
    #[inline]
    fn reduce_Directive_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected token definition".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#token-definition-must-defined"
                        .to_string(),
                    location: __rustylr_location_ident,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent token error semicolon
    #[inline]
    fn reduce_Directive_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected token name".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#token-definition-must-defined"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent merge ident Action semicolon
    #[inline]
    fn reduce_Directive_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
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
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut Action = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        {
            let Lexed::Ident(ident) = ident else { unreachable!() };
            data.merges
                .push((
                    Located::new(ident.to_string(), __rustylr_location_ident),
                    Action.map(|group| group.into_token_stream()),
                ));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent merge error semicolon
    #[inline]
    fn reduce_Directive_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected a nonterminal after %merge".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#merge"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent start ident semicolon
    #[inline]
    fn reduce_Directive_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        {
            let Lexed::Ident(ident) = ident else {
                unreachable!("StartDef-Ident");
            };
            data.start_rule_name
                .push(Located::new(ident.to_string(), __rustylr_location_ident));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent start error semicolon
    #[inline]
    fn reduce_Directive_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected start rule name".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#start-symbol-must-defined"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent tokentype [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant18(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_tokentype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__variant18(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut RustCode = __rustylr_data_2;
        {
            data.token_typename.push((__rustylr_location_tokentype, RustCode));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent tokentype semicolon
    #[inline]
    fn reduce_Directive_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_tokentype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected token type definition".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#token-type-must-defined"
                        .to_string(),
                    location: __rustylr_location_tokentype,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent userdata [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant18(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_userdata = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__variant18(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut RustCode = __rustylr_data_2;
        {
            data.userdata_typename.push((__rustylr_location_userdata, RustCode));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent userdata semicolon
    #[inline]
    fn reduce_Directive_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_userdata = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected userdata definition".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#userdata-type-optional"
                        .to_string(),
                    location: __rustylr_location_userdata,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent left IdentOrLiteral+ semicolon
    #[inline]
    fn reduce_Directive_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant19(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_left = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut IdentOrLiteral = match __data_stack.pop().unwrap() {
            Data::__variant19(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        {
            data.precedences
                .push((
                    __rustylr_location_left,
                    Some(Associativity::Left),
                    IdentOrLiteral,
                ));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent left error semicolon
    #[inline]
    fn reduce_Directive_12(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected <ident> to token or <literal>".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent right IdentOrLiteral+ semicolon
    #[inline]
    fn reduce_Directive_13(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant19(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_right = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut IdentOrLiteral = match __data_stack.pop().unwrap() {
            Data::__variant19(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        {
            data.precedences
                .push((
                    __rustylr_location_right,
                    Some(Associativity::Right),
                    IdentOrLiteral,
                ));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent right error semicolon
    #[inline]
    fn reduce_Directive_14(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected <ident> to token or <literal>".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent precedence IdentOrLiteral+ semicolon
    #[inline]
    fn reduce_Directive_15(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant19(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_precedence = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut IdentOrLiteral = match __data_stack.pop().unwrap() {
            Data::__variant19(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        {
            data.precedences.push((__rustylr_location_precedence, None, IdentOrLiteral));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent precedence error semicolon
    #[inline]
    fn reduce_Directive_16(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected <ident> to token or <literal>".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent errortype [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_17(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant18(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_errortype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__variant18(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut RustCode = __rustylr_data_2;
        {
            data.error_typename.push((__rustylr_location_errortype, RustCode));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent errortype semicolon
    #[inline]
    fn reduce_Directive_18(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_errortype = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected error type definition".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#error-type-optional"
                        .to_string(),
                    location: __rustylr_location_errortype,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent moduleprefix [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_19(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant18(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_moduleprefix = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__variant18(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut RustCode = __rustylr_data_2;
        {
            data.module_prefix.push((__rustylr_location_moduleprefix, RustCode));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent moduleprefix semicolon
    #[inline]
    fn reduce_Directive_20(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_moduleprefix = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected moduleprefix definition".to_string(),
                    link: "This is hidden directive, user must not use this explicitly"
                        .to_string(),
                    location: __rustylr_location_moduleprefix,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent lalr semicolon
    #[inline]
    fn reduce_Directive_21(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut lalr = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        {
            data.lalr = true;
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent lalr error semicolon
    #[inline]
    fn reduce_Directive_22(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected semicolon".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#lalr-parser-generation"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent optimize ident semicolon
    #[inline]
    fn reduce_Directive_23(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        {
            let Lexed::Ident(ident) = ident else { unreachable!("OptimizeDef-Ident") };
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
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent optimize error semicolon
    #[inline]
    fn reduce_Directive_24(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected none, balanced, speed or size after %optimize"
                        .to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#optimization-levels"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent location [^semicolon]+ semicolon
    #[inline]
    fn reduce_Directive_25(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant18(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_location = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__variant18(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut RustCode = __rustylr_data_2;
        {
            data.location_typename.push((__rustylr_location_location, RustCode));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent location semicolon
    #[inline]
    fn reduce_Directive_26(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_location = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let mut location = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected location type definition".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#location-tracking"
                        .to_string(),
                    location: __rustylr_location_location,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent deny ident semicolon
    #[inline]
    fn reduce_Directive_27(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        {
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
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent deny error semicolon
    #[inline]
    fn reduce_Directive_28(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected conflicts or ambiguity after %deny".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent allow ident semicolon
    #[inline]
    fn reduce_Directive_29(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        {
            let Lexed::Ident(ident) = ident else {
                unreachable!("AllowDef-Ident");
            };
            data.allowed_diagnostics
                .push((Located::new(ident.to_string(), __rustylr_location_ident), None));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent allow ident lparen AllowTarget rparen semicolon
    #[inline]
    fn reduce_Directive_30(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant11(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut __rustylr_location_ident = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut AllowTarget = match __data_stack.pop().unwrap() {
            Data::__variant11(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        {
            let Lexed::Ident(ident) = ident else {
                unreachable!("AllowDef-Ident");
            };
            data.allowed_diagnostics
                .push((
                    Located::new(ident.to_string(), __rustylr_location_ident),
                    Some(AllowTarget),
                ));
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent allow ident lparen error rparen semicolon
    #[inline]
    fn reduce_Directive_31(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 7);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected diagnostic suppression target".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent allow error semicolon
    #[inline]
    fn reduce_Directive_32(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 4);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected diagnostic name".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#diagnostic-suppression"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent error semicolon
    #[inline]
    fn reduce_Directive_33(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <Location as ::rusty_lr_core::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        {
            data.error_recovered
                .push(RecoveredError {
                    message: "Expected directive, e.g. %token, %start, ...".to_string(),
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#syntax"
                        .to_string(),
                    location: __rustylr_location_error,
                });
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///GrammarLine -> Rule
    #[inline]
    fn reduce_GrammarLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut Rule = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        {
            data.rules.push(Rule);
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///MappedSymbol+ -> MappedSymbol
    #[inline]
    fn reduce__MappedSymbolPlusInner16_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant12(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MappedSymbol+ -> MappedSymbol+ MappedSymbol
    #[inline]
    fn reduce__MappedSymbolPlusInner16_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant12(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => *val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant12(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///MappedSymbol* -> MappedSymbol+
    #[inline]
    fn reduce__MappedSymbolStar17_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant12(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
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
    ///MappedSymbol* ->
    #[inline]
    fn reduce__MappedSymbolStar17_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant12(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PrecDef+ -> PrecDef
    #[inline]
    fn reduce__PrecDefPlusInner18_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant13(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PrecDef+ -> PrecDef+ PrecDef
    #[inline]
    fn reduce__PrecDefPlusInner18_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant13(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant13(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///PrecDef* -> PrecDef+
    #[inline]
    fn reduce__PrecDefStar19_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant13(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant13(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant13(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PrecDef* ->
    #[inline]
    fn reduce__PrecDefStar19_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant13(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///caret? -> caret
    #[inline]
    fn reduce__caretQuestion20_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant14(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///caret? ->
    #[inline]
    fn reduce__caretQuestion20_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant14(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem+ -> TerminalSetItem
    #[inline]
    fn reduce__TerminalSetItemPlusInner21_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant7(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant15(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem+ -> TerminalSetItem+ TerminalSetItem
    #[inline]
    fn reduce__TerminalSetItemPlusInner21_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant15(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant7(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant15(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///TerminalSetItem* -> TerminalSetItem+
    #[inline]
    fn reduce__TerminalSetItemStar22_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant15(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant15(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant15(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TerminalSetItem* ->
    #[inline]
    fn reduce__TerminalSetItemStar22_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant15(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern+ -> Pattern
    #[inline]
    fn reduce__PatternPlusInner23_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant9(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant16(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern+ -> Pattern+ Pattern
    #[inline]
    fn reduce__PatternPlusInner23_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant16(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant16(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Pattern* -> Pattern+
    #[inline]
    fn reduce__PatternStar24_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant16(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant16(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant16(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern* ->
    #[inline]
    fn reduce__PatternStar24_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant16(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Pattern*, pipe, +) -> Pattern*
    #[inline]
    fn reduce___PatternStar24SepPlusInner25_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant16(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant16(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant17(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +) pipe Pattern*
    #[inline]
    fn reduce___PatternStar24SepPlusInner25_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant17(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant16(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant17(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +)
    #[inline]
    fn reduce___PatternStar24SepPlus26_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant17(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant17(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant17(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///question? -> question
    #[inline]
    fn reduce__questionQuestion28_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant14(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///question? ->
    #[inline]
    fn reduce__questionQuestion28_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant14(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///[^semicolon]+ -> [^semicolon]
    #[inline]
    fn reduce___TermSet29PlusInner30_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant18(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///[^semicolon]+ -> [^semicolon]+ [^semicolon]
    #[inline]
    fn reduce___TermSet29PlusInner30_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant18(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant18(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///[^semicolon]+ -> [^semicolon]+
    #[inline]
    fn reduce___TermSet29Plus31_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant18(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant18(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant18(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///IdentOrLiteral+ -> IdentOrLiteral
    #[inline]
    fn reduce__IdentOrLiteralPlusInner32_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant10(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant10(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant19(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///IdentOrLiteral+ -> IdentOrLiteral+ IdentOrLiteral
    #[inline]
    fn reduce__IdentOrLiteralPlusInner32_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant10(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant19(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant10(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant19(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///IdentOrLiteral+ -> IdentOrLiteral+
    #[inline]
    fn reduce__IdentOrLiteralPlus33_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        lookahead: &::rusty_lr_core::TerminalSymbol<Lexed>,
        data: &mut GrammarArgs,
        __rustylr_location0: &mut Location,
    ) -> Result<(), ::rusty_lr_core::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant19(_)))
            );
        }
        if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant19(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant19(__res));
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
impl ::rusty_lr_core::parser::semantic_value::SemanticValue for Data {
    type Term = Lexed;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr_core::DefaultReduceActionError;
    type UserData = GrammarArgs;
    type Location = Location;
    const ELIDE_NOOP_LOCATION_STACK: bool = <Location as ::rusty_lr_core::Location>::IS_NOOP;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(term: Self::Term) -> Self {
        Self::__terminals(term)
    }
    fn reduce_action(
        data_stack: &mut Vec<Self>,
        location_stack: &mut Vec<Location>,
        push_data: bool,
        rule_index: usize,
        lookahead: &::rusty_lr_core::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), Self::ReduceActionError> {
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
                Self::reduce_Action_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            49usize => {
                Self::reduce_Action_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            50usize => {
                Self::reduce_Action_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            51usize => {
                Self::reduce_IdentOrLiteral_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce_IdentOrLiteral_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            53usize => {
                Self::reduce_IdentOrLiteral_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            54usize => {
                Self::reduce_AllowTarget_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            55usize => {
                Self::reduce_AllowTarget_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce_AllowTarget_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            57usize => {
                Self::reduce_AllowTarget_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            58usize => {
                Self::reduce_AllowTarget_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            59usize => {
                Self::reduce_AllowTarget_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            60usize => {
                Self::reduce_AllowTarget_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            61usize => {
                Self::reduce_Directive_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            62usize => {
                Self::reduce_Directive_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            63usize => {
                Self::reduce_Directive_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            64usize => {
                Self::reduce_Directive_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            65usize => {
                Self::reduce_Directive_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            66usize => {
                Self::reduce_Directive_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            67usize => {
                Self::reduce_Directive_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            68usize => {
                Self::reduce_Directive_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            69usize => {
                Self::reduce_Directive_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            70usize => {
                Self::reduce_Directive_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            71usize => {
                Self::reduce_Directive_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            72usize => {
                Self::reduce_Directive_11(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            73usize => {
                Self::reduce_Directive_12(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            74usize => {
                Self::reduce_Directive_13(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            75usize => {
                Self::reduce_Directive_14(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            76usize => {
                Self::reduce_Directive_15(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            77usize => {
                Self::reduce_Directive_16(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            78usize => {
                Self::reduce_Directive_17(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            79usize => {
                Self::reduce_Directive_18(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            80usize => {
                Self::reduce_Directive_19(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            81usize => {
                Self::reduce_Directive_20(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            82usize => {
                Self::reduce_Directive_21(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            83usize => {
                Self::reduce_Directive_22(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            84usize => {
                Self::reduce_Directive_23(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            85usize => {
                Self::reduce_Directive_24(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            86usize => {
                Self::reduce_Directive_25(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            87usize => {
                Self::reduce_Directive_26(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            88usize => {
                Self::reduce_Directive_27(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            89usize => {
                Self::reduce_Directive_28(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            90usize => {
                Self::reduce_Directive_29(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            91usize => {
                Self::reduce_Directive_30(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            92usize => {
                Self::reduce_Directive_31(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            93usize => {
                Self::reduce_Directive_32(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            94usize => {
                Self::reduce_Directive_33(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            95usize => {
                Self::reduce_GrammarLine_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            98usize => {
                Self::reduce__MappedSymbolPlusInner16_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            99usize => {
                Self::reduce__MappedSymbolPlusInner16_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            100usize => {
                Self::reduce__MappedSymbolStar17_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            101usize => {
                Self::reduce__MappedSymbolStar17_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            102usize => {
                Self::reduce__PrecDefPlusInner18_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            103usize => {
                Self::reduce__PrecDefPlusInner18_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            104usize => {
                Self::reduce__PrecDefStar19_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            105usize => {
                Self::reduce__PrecDefStar19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            106usize => {
                Self::reduce__caretQuestion20_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            107usize => {
                Self::reduce__caretQuestion20_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            108usize => {
                Self::reduce__TerminalSetItemPlusInner21_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce__TerminalSetItemPlusInner21_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce__TerminalSetItemStar22_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            111usize => {
                Self::reduce__TerminalSetItemStar22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            112usize => {
                Self::reduce__PatternPlusInner23_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            113usize => {
                Self::reduce__PatternPlusInner23_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            114usize => {
                Self::reduce__PatternStar24_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            115usize => {
                Self::reduce__PatternStar24_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            116usize => {
                Self::reduce___PatternStar24SepPlusInner25_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            117usize => {
                Self::reduce___PatternStar24SepPlusInner25_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            118usize => {
                Self::reduce___PatternStar24SepPlus26_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            121usize => {
                Self::reduce__questionQuestion28_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            122usize => {
                Self::reduce__questionQuestion28_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            166usize => {
                Self::reduce___TermSet29PlusInner30_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            167usize => {
                Self::reduce___TermSet29PlusInner30_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            168usize => {
                Self::reduce___TermSet29Plus31_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            169usize => {
                Self::reduce__IdentOrLiteralPlusInner32_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            170usize => {
                Self::reduce__IdentOrLiteralPlusInner32_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            171usize => {
                Self::reduce__IdentOrLiteralPlus33_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            120usize => {
                data_stack.push(Self::Empty);
                Ok(())
            }
            119usize | 172usize => {
                if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            173usize => {
                if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                let new_len = data_stack.len() - 2usize;
                data_stack.truncate(new_len + 1);
                data_stack[new_len] = Self::Empty;
                Ok(())
            }
            _ => {
                unreachable!("Invalid Rule: {}", rule_index);
            }
        }
    }
}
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
unsafe impl ::std::marker::Send for Parser {}
unsafe impl ::std::marker::Sync for Parser {}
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
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                static RULE_NAMES: &[u32] = &[
                    0, 0, 1, 1, 2, 2, 3, 4, 4, 4, 4, 4, 5, 5, 5, 6, 6, 6, 6, 6, 6, 6, 6,
                    6, 7, 7, 7, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,
                    8, 8, 9, 9, 9, 10, 10, 10, 11, 11, 11, 11, 11, 11, 11, 12, 12, 12,
                    12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
                    12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 13, 13, 14,
                    15, 15, 16, 16, 17, 17, 18, 18, 19, 19, 20, 20, 21, 21, 22, 22, 23,
                    23, 24, 24, 25, 26, 26, 27, 27, 28, 28, 28, 28, 28, 28, 28, 28, 28,
                    28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28,
                    28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28,
                    29, 29, 30, 31, 31, 32, 33, 33, 34,
                ];
                static RULE_LENGTHS: &[u32] = &[
                    5, 6, 1, 0, 3, 1, 3, 3, 3, 3, 3, 2, 1, 3, 3, 1, 3, 3, 1, 3, 3, 1, 3,
                    3, 4, 4, 1, 1, 2, 3, 2, 3, 2, 3, 2, 1, 3, 3, 1, 1, 1, 1, 3, 8, 10,
                    10, 8, 9, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 3, 3, 1, 5, 4, 4, 5, 4, 4, 4,
                    4, 3, 4, 3, 4, 4, 4, 4, 4, 4, 4, 3, 4, 3, 3, 4, 4, 4, 4, 3, 4, 4, 4,
                    7, 7, 4, 3, 1, 1, 1, 1, 2, 1, 0, 1, 2, 1, 0, 1, 0, 1, 2, 1, 0, 1, 2,
                    1, 0, 1, 3, 1, 1, 0, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 2, 1, 1, 2, 3,
                ];
                static SHIFT_TERM_DATA: &[u32] = &[
                    2147516462, 2147549184, 3571716, 2147581967, 163842, 2147680256,
                    294919, 327688, 2147876875, 2147909644, 2147942413, 2147975182,
                    524305, 557075, 229381, 2147745792, 294919, 327688, 2147876875,
                    2147909644, 2147942413, 2147975182, 524305, 557075, 2150006828,
                    2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413,
                    2147975182, 524305, 557075, 2147745792, 294919, 327688, 2147876875,
                    2147909644, 2147942413, 2147975182, 524305, 557075, 2148859948,
                    2148073478, 2148139008, 2148270091, 2148401165, 2148532268, 688171,
                    2148204544, 2148237356, 819243, 2148335627, 2148368428, 950315,
                    2148466701, 2148499500, 1081364, 2148139008, 2148270091, 2148401165,
                    1245204, 1343497, 2148958247, 1540136, 1605673, 1671210, 1703979,
                    2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413,
                    2147975182, 524305, 557075, 1409042, 2148958247, 1540136, 1605673,
                    1671210, 1703979, 1507369, 1572905, 1638441, 2147745792, 294919,
                    327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305,
                    557075, 2148958247, 1540136, 1605673, 1671210, 2147745792, 294919,
                    327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305,
                    557075, 2148958247, 1540136, 1605673, 1671210, 1703979, 1900547,
                    2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413,
                    2147975182, 524305, 557075, 1998866, 2064393, 2148958247, 1540136,
                    1605673, 1671210, 1703979, 2149875756, 2097191, 2228264, 2149810220,
                    2149613609, 2195474, 2149613609, 2293778, 2359314, 2424850, 2490386,
                    2148958247, 1540136, 1605673, 1671210, 1703979, 2621443, 3440678,
                    2150957100, 2147680256, 294919, 327688, 2147876875, 2147909644,
                    2147942413, 2147975182, 524305, 557075, 2148958247, 1540136, 1605673,
                    1671210, 1703979, 2147680256, 294919, 327688, 2147876875, 2147909644,
                    2147942413, 2147975182, 524305, 557075, 2850820, 2883615, 3080226,
                    2150662188, 2150400000, 2150432779, 2150465549, 2150498348,
                    2150596618, 2150629420, 2850820, 2150826000, 2150858796, 3506214,
                    3604501, 3866646, 4030487, 4358168, 4554777, 4718618, 4849691,
                    4980764, 5111837, 2152726558, 5373984, 5537825, 2153185315, 5832740,
                    6455333, 2154102828, 2150400000, 2150432779, 2150465549, 2151120940,
                    3670054, 2150400000, 2150432779, 2150465549, 3833894, 2150400000,
                    2150432779, 2150465549, 2151383084, 3932198, 3997734, 2151546880,
                    2151776300, 2151612416, 2151612417, 2151612418, 2151612419,
                    2151612420, 2151612421, 2151612422, 2151612423, 2151612424,
                    2151612425, 2151612426, 2151612427, 2151612428, 2151612429,
                    2151612430, 2151612431, 2151612432, 2151612433, 2151612434,
                    2151612435, 2151612436, 2151612437, 2151612438, 2151612439,
                    2151612440, 2151612441, 2151612442, 2151612443, 2151612444,
                    2151612445, 2151612446, 2151612447, 2151612448, 2151612449,
                    2151612450, 2151612451, 2151612452, 2151612453, 4096038, 2151612455,
                    2151612456, 2151612457, 2151612458, 2151612459, 2151677952,
                    2151677953, 2151677954, 2151677955, 2151677956, 2151677957,
                    2151677958, 2151677959, 2151677960, 2151677961, 2151677962,
                    2151677963, 2151677964, 2151677965, 2151677966, 2151677967,
                    2151677968, 2151677969, 2151677970, 2151677971, 2151677972,
                    2151677973, 2151677974, 2151677975, 2151677976, 2151677977,
                    2151677978, 2151677979, 2151677980, 2151677981, 2151677982,
                    2151677983, 2151677984, 2151677985, 2151677986, 2151677987,
                    2151677988, 2151677989, 2151677991, 2151677992, 2151677993,
                    2151677994, 2151677995, 4259878, 4325414, 2151874560, 2151972908,
                    2150826000, 2150858796, 4456486, 4522022, 2152071168, 2152136748,
                    4620326, 4685862, 2151612416, 2151612417, 2151612418, 2151612419,
                    2151612420, 2151612421, 2151612422, 2151612423, 2151612424,
                    2151612425, 2151612426, 2151612427, 2151612428, 2151612429,
                    2151612430, 2151612431, 2151612432, 2151612433, 2151612434,
                    2151612435, 2151612436, 2151612437, 2151612438, 2151612439,
                    2151612440, 2151612441, 2151612442, 2151612443, 2151612444,
                    2151612445, 2151612446, 2151612447, 2151612448, 2151612449,
                    2151612450, 2151612451, 2151612452, 2151612453, 4751398, 2151612455,
                    2151612456, 2151612457, 2151612458, 2151612459, 4816934, 2151612416,
                    2151612417, 2151612418, 2151612419, 2151612420, 2151612421,
                    2151612422, 2151612423, 2151612424, 2151612425, 2151612426,
                    2151612427, 2151612428, 2151612429, 2151612430, 2151612431,
                    2151612432, 2151612433, 2151612434, 2151612435, 2151612436,
                    2151612437, 2151612438, 2151612439, 2151612440, 2151612441,
                    2151612442, 2151612443, 2151612444, 2151612445, 2151612446,
                    2151612447, 2151612448, 2151612449, 2151612450, 2151612451,
                    2151612452, 2151612453, 4882470, 2151612455, 2151612456, 2151612457,
                    2151612458, 2151612459, 4948006, 2151612416, 2151612417, 2151612418,
                    2151612419, 2151612420, 2151612421, 2151612422, 2151612423,
                    2151612424, 2151612425, 2151612426, 2151612427, 2151612428,
                    2151612429, 2151612430, 2151612431, 2151612432, 2151612433,
                    2151612434, 2151612435, 2151612436, 2151612437, 2151612438,
                    2151612439, 2151612440, 2151612441, 2151612442, 2151612443,
                    2151612444, 2151612445, 2151612446, 2151612447, 2151612448,
                    2151612449, 2151612450, 2151612451, 2151612452, 2151612453, 5013542,
                    2151612455, 2151612456, 2151612457, 2151612458, 2151612459, 5079078,
                    2151612416, 2151612417, 2151612418, 2151612419, 2151612420,
                    2151612421, 2151612422, 2151612423, 2151612424, 2151612425,
                    2151612426, 2151612427, 2151612428, 2151612429, 2151612430,
                    2151612431, 2151612432, 2151612433, 2151612434, 2151612435,
                    2151612436, 2151612437, 2151612438, 2151612439, 2151612440,
                    2151612441, 2151612442, 2151612443, 2151612444, 2151612445,
                    2151612446, 2151612447, 2151612448, 2151612449, 2151612450,
                    2151612451, 2151612452, 2151612453, 5144614, 2151612455, 2151612456,
                    2151612457, 2151612458, 2151612459, 5210150, 5275686, 2152792108,
                    5341222, 2150400000, 2150432779, 2150465549, 2152890412, 5439526,
                    5505062, 2153054208, 2153119788, 5603366, 5668902, 2151612416,
                    2151612417, 2151612418, 2151612419, 2151612420, 2151612421,
                    2151612422, 2151612423, 2151612424, 2151612425, 2151612426,
                    2151612427, 2151612428, 2151612429, 2151612430, 2151612431,
                    2151612432, 2151612433, 2151612434, 2151612435, 2151612436,
                    2151612437, 2151612438, 2151612439, 2151612440, 2151612441,
                    2151612442, 2151612443, 2151612444, 2151612445, 2151612446,
                    2151612447, 2151612448, 2151612449, 2151612450, 2151612451,
                    2151612452, 2151612453, 5734438, 2151612455, 2151612456, 2151612457,
                    2151612458, 2151612459, 5799974, 2153349120, 2153873452, 5898257,
                    6357030, 2153414656, 294919, 5963784, 2153480203, 2153578509, 557075,
                    2153676844, 6029355, 2153545739, 6127659, 2153644045, 6422566,
                    2153971712, 2154037292, 6520870, 6586406, 6651942, 2147549184,
                    3571716, 2154299437,
                ];
                static SHIFT_TERM_OFFSETS: &[u32] = &[
                    0, 1, 3, 4, 4, 5, 14, 15, 25, 25, 25, 25, 34, 34, 34, 34, 34, 44, 45,
                    45, 49, 50, 52, 52, 52, 53, 55, 55, 55, 56, 58, 58, 58, 59, 59, 59,
                    62, 62, 63, 63, 63, 69, 78, 79, 79, 84, 85, 85, 86, 86, 87, 87, 87,
                    96, 100, 109, 114, 114, 115, 124, 124, 125, 125, 132, 135, 136, 136,
                    137, 137, 138, 139, 139, 140, 140, 141, 141, 142, 142, 142, 147, 150,
                    159, 159, 159, 164, 173, 173, 174, 177, 181, 181, 181, 181, 181, 181,
                    183, 183, 183, 183, 183, 184, 184, 186, 186, 186, 186, 186, 187, 187,
                    187, 203, 207, 208, 208, 208, 211, 211, 212, 212, 216, 217, 217, 218,
                    218, 220, 264, 264, 264, 307, 307, 308, 308, 309, 309, 311, 313, 314,
                    314, 315, 315, 317, 318, 318, 319, 319, 363, 363, 364, 364, 408, 408,
                    409, 409, 453, 453, 454, 454, 498, 498, 499, 499, 501, 501, 502, 502,
                    506, 507, 507, 508, 508, 510, 511, 511, 512, 512, 556, 556, 557, 557,
                    559, 561, 568, 568, 568, 569, 570, 570, 571, 572, 572, 572, 572, 572,
                    572, 572, 572, 573, 573, 575, 576, 576, 577, 577, 578, 578, 578, 580,
                    580, 581, 581,
                ];
                static SHIFT_NONTERM_DATA: &[u32] = &[
                    2154168320, 6717452, 2154201101, 2154266638, 6783009, 2147614721,
                    2150072322, 2151022595, 2150170629, 2148761607, 2150203400,
                    2150236175, 2150301712, 2148761607, 2150039560, 2148761607,
                    2148794376, 2148761607, 2148925448, 2149253142, 2149318679,
                    2149351448, 2149449753, 2148106259, 2148597766, 2148630548,
                    2148696085, 2148663302, 2148761607, 2149515272, 2148761607,
                    2149220360, 2148761607, 2149285896, 2148761607, 2148925448,
                    2149253142, 2149416983, 2149941274, 2149646363, 2149744667,
                    2150137859, 2150170629, 2148761607, 2150203400, 2150236175,
                    2150301712, 2150268933, 2148761607, 2150203400, 2150694916,
                    2150727697, 2150793234, 2150531082, 2150760452, 2150891529,
                    2151186442, 2151219231, 2151284768, 2151251978, 2151186442,
                    2151219231, 2151448608, 2151612444, 2151645213, 2151710750,
                    2151677980, 2151907337, 2151612444, 2151645213, 2152267806,
                    2151612444, 2151645213, 2152398878, 2151612444, 2151645213,
                    2152529950, 2151612444, 2151645213, 2152661022, 2151186442,
                    2151219231, 2152955936, 2151612444, 2151645213, 2153250846,
                    2153742343, 2153775115, 2154168320, 6717452, 2154201101, 2154233889,
                ];
                static SHIFT_NONTERM_OFFSETS: &[u32] = &[
                    0, 0, 5, 6, 6, 6, 13, 13, 15, 15, 15, 15, 17, 17, 17, 17, 17, 23, 24,
                    24, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27,
                    28, 28, 28, 28, 28, 28, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30,
                    32, 32, 34, 34, 34, 34, 38, 38, 38, 38, 39, 39, 40, 40, 40, 40, 41,
                    41, 41, 41, 41, 41, 41, 41, 41, 41, 41, 41, 47, 47, 47, 47, 50, 50,
                    53, 53, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 54, 55, 55, 56, 56,
                    56, 56, 56, 56, 56, 56, 56, 59, 59, 59, 59, 60, 60, 60, 60, 63, 63,
                    63, 63, 63, 63, 66, 66, 66, 67, 67, 67, 67, 67, 67, 67, 68, 68, 68,
                    68, 68, 68, 68, 68, 68, 68, 71, 71, 71, 71, 74, 74, 74, 74, 77, 77,
                    77, 77, 80, 80, 80, 80, 80, 80, 80, 80, 83, 83, 83, 83, 83, 83, 83,
                    83, 83, 83, 86, 86, 86, 86, 86, 86, 88, 88, 88, 88, 88, 88, 88, 88,
                    88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88,
                    92, 92, 92, 92,
                ];
                static REDUCE_DATA: &[u32] = &[
                    2, 1, 3, 2, 1, 2, 3, 1, 101, 4, 1, 101, 16, 1, 101, 38, 1, 101, 44,
                    1, 101, 0, 1, 27, 3, 1, 27, 4, 1, 27, 7, 1, 27, 8, 1, 27, 11, 1, 27,
                    12, 1, 27, 13, 1, 27, 14, 1, 27, 16, 1, 27, 17, 1, 27, 19, 1, 27, 38,
                    1, 27, 39, 1, 27, 40, 1, 27, 41, 1, 27, 42, 1, 27, 43, 1, 27, 44, 1,
                    27, 0, 1, 27, 3, 1, 27, 4, 1, 27, 7, 1, 27, 8, 1, 27, 9, 1, 27, 11,
                    1, 27, 12, 1, 27, 13, 1, 27, 14, 1, 27, 16, 1, 27, 17, 1, 27, 18, 1,
                    27, 19, 1, 27, 38, 1, 27, 39, 1, 27, 40, 1, 27, 41, 1, 27, 42, 1, 27,
                    43, 1, 27, 44, 1, 27, 0, 1, 26, 3, 1, 26, 4, 1, 26, 7, 1, 26, 8, 1,
                    26, 9, 1, 26, 11, 1, 26, 12, 1, 26, 13, 1, 26, 14, 1, 26, 16, 1, 26,
                    17, 1, 26, 18, 1, 26, 19, 1, 26, 38, 1, 26, 39, 1, 26, 40, 1, 26, 41,
                    1, 26, 42, 1, 26, 43, 1, 26, 44, 1, 26, 0, 1, 38, 3, 1, 38, 4, 1, 38,
                    7, 1, 38, 8, 1, 38, 9, 1, 38, 11, 1, 38, 12, 1, 38, 13, 1, 38, 14, 1,
                    38, 16, 1, 38, 17, 1, 38, 18, 1, 38, 19, 1, 38, 38, 1, 38, 39, 1, 38,
                    40, 1, 38, 41, 1, 38, 42, 1, 38, 43, 1, 38, 44, 1, 38, 0, 1, 39, 3,
                    1, 39, 4, 1, 39, 7, 1, 39, 8, 1, 39, 9, 1, 39, 11, 1, 39, 12, 1, 39,
                    13, 1, 39, 14, 1, 39, 16, 1, 39, 17, 1, 39, 18, 1, 39, 19, 1, 39, 38,
                    1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1, 39, 44, 1,
                    39, 0, 1, 40, 3, 1, 40, 4, 1, 40, 7, 1, 40, 8, 1, 40, 9, 1, 40, 11,
                    1, 40, 12, 1, 40, 13, 1, 40, 14, 1, 40, 16, 1, 40, 17, 1, 40, 18, 1,
                    40, 19, 1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40,
                    43, 1, 40, 44, 1, 40, 0, 1, 41, 3, 1, 41, 4, 1, 41, 7, 1, 41, 8, 1,
                    41, 9, 1, 41, 11, 1, 41, 12, 1, 41, 13, 1, 41, 14, 1, 41, 16, 1, 41,
                    17, 1, 41, 18, 1, 41, 19, 1, 41, 38, 1, 41, 39, 1, 41, 40, 1, 41, 41,
                    1, 41, 42, 1, 41, 43, 1, 41, 44, 1, 41, 3, 1, 115, 18, 1, 115, 0, 1,
                    107, 11, 1, 107, 13, 1, 107, 20, 1, 107, 44, 1, 107, 0, 1, 106, 11,
                    1, 106, 13, 1, 106, 20, 1, 106, 44, 1, 106, 20, 1, 111, 0, 1, 15, 11,
                    1, 15, 13, 1, 15, 20, 1, 15, 0, 1, 16, 11, 1, 16, 13, 1, 16, 20, 1,
                    16, 0, 1, 17, 11, 1, 17, 13, 1, 17, 20, 1, 17, 0, 1, 21, 11, 1, 21,
                    13, 1, 21, 20, 1, 21, 0, 1, 22, 11, 1, 22, 13, 1, 22, 20, 1, 22, 0,
                    1, 23, 11, 1, 23, 13, 1, 23, 20, 1, 23, 0, 1, 18, 11, 1, 18, 13, 1,
                    18, 20, 1, 18, 0, 1, 19, 11, 1, 19, 13, 1, 19, 20, 1, 19, 0, 1, 20,
                    11, 1, 20, 13, 1, 20, 20, 1, 20, 0, 1, 25, 3, 1, 25, 4, 1, 25, 7, 1,
                    25, 8, 1, 25, 9, 1, 25, 11, 1, 25, 12, 1, 25, 13, 1, 25, 14, 1, 25,
                    16, 1, 25, 17, 1, 25, 18, 1, 25, 19, 1, 25, 38, 1, 25, 39, 1, 25, 40,
                    1, 25, 41, 1, 25, 42, 1, 25, 43, 1, 25, 44, 1, 25, 0, 1, 108, 11, 1,
                    108, 13, 1, 108, 20, 1, 108, 20, 1, 110, 0, 1, 109, 11, 1, 109, 13,
                    1, 109, 20, 1, 109, 0, 1, 24, 3, 1, 24, 4, 1, 24, 7, 1, 24, 8, 1, 24,
                    9, 1, 24, 11, 1, 24, 12, 1, 24, 13, 1, 24, 14, 1, 24, 16, 1, 24, 17,
                    1, 24, 18, 1, 24, 19, 1, 24, 38, 1, 24, 39, 1, 24, 40, 1, 24, 41, 1,
                    24, 42, 1, 24, 43, 1, 24, 44, 1, 24, 0, 1, 35, 3, 1, 35, 4, 1, 35, 7,
                    1, 35, 8, 1, 35, 9, 1, 35, 11, 1, 35, 12, 1, 35, 13, 1, 35, 14, 1,
                    35, 16, 1, 35, 17, 1, 35, 18, 1, 35, 19, 1, 35, 38, 1, 35, 39, 1, 35,
                    40, 1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35, 0, 1, 37, 3,
                    1, 37, 4, 1, 37, 7, 1, 37, 8, 1, 37, 9, 1, 37, 11, 1, 37, 12, 1, 37,
                    13, 1, 37, 14, 1, 37, 16, 1, 37, 17, 1, 37, 18, 1, 37, 19, 1, 37, 38,
                    1, 37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44, 1,
                    37, 0, 1, 112, 3, 1, 112, 7, 1, 112, 8, 1, 112, 11, 1, 112, 12, 1,
                    112, 13, 1, 112, 14, 1, 112, 17, 1, 112, 18, 1, 112, 19, 1, 112, 0,
                    1, 28, 3, 1, 28, 4, 1, 28, 7, 1, 28, 8, 1, 28, 9, 1, 28, 11, 1, 28,
                    12, 1, 28, 13, 1, 28, 14, 1, 28, 16, 1, 28, 17, 1, 28, 18, 1, 28, 19,
                    1, 28, 38, 1, 28, 39, 1, 28, 40, 1, 28, 42, 1, 28, 43, 1, 28, 44, 1,
                    28, 0, 1, 29, 3, 1, 29, 4, 1, 29, 7, 1, 29, 8, 1, 29, 9, 1, 29, 11,
                    1, 29, 12, 1, 29, 13, 1, 29, 14, 1, 29, 16, 1, 29, 17, 1, 29, 18, 1,
                    29, 19, 1, 29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29,
                    43, 1, 29, 44, 1, 29, 0, 1, 30, 3, 1, 30, 4, 1, 30, 7, 1, 30, 8, 1,
                    30, 9, 1, 30, 11, 1, 30, 12, 1, 30, 13, 1, 30, 14, 1, 30, 16, 1, 30,
                    17, 1, 30, 18, 1, 30, 19, 1, 30, 38, 1, 30, 39, 1, 30, 40, 1, 30, 42,
                    1, 30, 43, 1, 30, 44, 1, 30, 0, 1, 31, 3, 1, 31, 4, 1, 31, 7, 1, 31,
                    8, 1, 31, 9, 1, 31, 11, 1, 31, 12, 1, 31, 13, 1, 31, 14, 1, 31, 16,
                    1, 31, 17, 1, 31, 18, 1, 31, 19, 1, 31, 38, 1, 31, 39, 1, 31, 40, 1,
                    31, 41, 1, 31, 42, 1, 31, 43, 1, 31, 44, 1, 31, 0, 1, 32, 3, 1, 32,
                    4, 1, 32, 7, 1, 32, 8, 1, 32, 9, 1, 32, 11, 1, 32, 12, 1, 32, 13, 1,
                    32, 14, 1, 32, 16, 1, 32, 17, 1, 32, 18, 1, 32, 19, 1, 32, 38, 1, 32,
                    39, 1, 32, 40, 1, 32, 42, 1, 32, 43, 1, 32, 44, 1, 32, 0, 1, 33, 3,
                    1, 33, 4, 1, 33, 7, 1, 33, 8, 1, 33, 9, 1, 33, 11, 1, 33, 12, 1, 33,
                    13, 1, 33, 14, 1, 33, 16, 1, 33, 17, 1, 33, 18, 1, 33, 19, 1, 33, 38,
                    1, 33, 39, 1, 33, 40, 1, 33, 41, 1, 33, 42, 1, 33, 43, 1, 33, 44, 1,
                    33, 0, 1, 34, 3, 1, 34, 4, 1, 34, 7, 1, 34, 8, 1, 34, 9, 1, 34, 11,
                    1, 34, 12, 1, 34, 13, 1, 34, 14, 1, 34, 16, 1, 34, 17, 1, 34, 18, 1,
                    34, 19, 1, 34, 38, 1, 34, 39, 1, 34, 40, 1, 34, 41, 1, 34, 42, 1, 34,
                    43, 1, 34, 44, 1, 34, 0, 1, 42, 3, 1, 42, 4, 1, 42, 7, 1, 42, 8, 1,
                    42, 9, 1, 42, 11, 1, 42, 12, 1, 42, 13, 1, 42, 14, 1, 42, 16, 1, 42,
                    17, 1, 42, 18, 1, 42, 19, 1, 42, 38, 1, 42, 43, 1, 42, 44, 1, 42, 3,
                    1, 114, 18, 1, 114, 0, 1, 113, 3, 1, 113, 7, 1, 113, 8, 1, 113, 11,
                    1, 113, 12, 1, 113, 13, 1, 113, 14, 1, 113, 17, 1, 113, 18, 1, 113,
                    19, 1, 113, 3, 1, 116, 18, 1, 116, 18, 1, 118, 3, 1, 115, 18, 1, 115,
                    3, 1, 117, 18, 1, 117, 0, 1, 36, 3, 1, 36, 4, 1, 36, 7, 1, 36, 8, 1,
                    36, 9, 1, 36, 11, 1, 36, 12, 1, 36, 13, 1, 36, 14, 1, 36, 16, 1, 36,
                    17, 1, 36, 18, 1, 36, 19, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1, 36, 41,
                    1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 18, 1, 120, 18, 1, 119, 18,
                    1, 122, 18, 1, 121, 0, 1, 44, 3, 1, 44, 4, 1, 44, 7, 1, 44, 8, 1, 44,
                    9, 1, 44, 11, 1, 44, 12, 1, 44, 13, 1, 44, 14, 1, 44, 16, 1, 44, 17,
                    1, 44, 18, 1, 44, 19, 1, 44, 38, 1, 44, 39, 1, 44, 40, 1, 44, 41, 1,
                    44, 42, 1, 44, 43, 1, 44, 44, 1, 44, 18, 1, 122, 0, 1, 45, 3, 1, 45,
                    4, 1, 45, 7, 1, 45, 8, 1, 45, 9, 1, 45, 11, 1, 45, 12, 1, 45, 13, 1,
                    45, 14, 1, 45, 16, 1, 45, 17, 1, 45, 18, 1, 45, 19, 1, 45, 38, 1, 45,
                    39, 1, 45, 40, 1, 45, 41, 1, 45, 42, 1, 45, 43, 1, 45, 44, 1, 45, 0,
                    1, 47, 3, 1, 47, 4, 1, 47, 7, 1, 47, 8, 1, 47, 9, 1, 47, 11, 1, 47,
                    12, 1, 47, 13, 1, 47, 14, 1, 47, 16, 1, 47, 17, 1, 47, 18, 1, 47, 19,
                    1, 47, 38, 1, 47, 39, 1, 47, 40, 1, 47, 41, 1, 47, 42, 1, 47, 43, 1,
                    47, 44, 1, 47, 0, 1, 46, 3, 1, 46, 4, 1, 46, 7, 1, 46, 8, 1, 46, 9,
                    1, 46, 11, 1, 46, 12, 1, 46, 13, 1, 46, 14, 1, 46, 16, 1, 46, 17, 1,
                    46, 18, 1, 46, 19, 1, 46, 38, 1, 46, 39, 1, 46, 40, 1, 46, 41, 1, 46,
                    42, 1, 46, 43, 1, 46, 44, 1, 46, 0, 1, 43, 3, 1, 43, 4, 1, 43, 7, 1,
                    43, 8, 1, 43, 9, 1, 43, 11, 1, 43, 12, 1, 43, 13, 1, 43, 14, 1, 43,
                    16, 1, 43, 17, 1, 43, 18, 1, 43, 19, 1, 43, 38, 1, 43, 39, 1, 43, 40,
                    1, 43, 41, 1, 43, 42, 1, 43, 43, 1, 43, 44, 1, 43, 0, 1, 14, 3, 1,
                    14, 4, 1, 14, 7, 1, 14, 8, 1, 14, 11, 1, 14, 12, 1, 14, 13, 1, 14,
                    14, 1, 14, 16, 1, 14, 17, 1, 14, 19, 1, 14, 38, 1, 14, 44, 1, 14, 0,
                    1, 13, 3, 1, 13, 4, 1, 13, 7, 1, 13, 8, 1, 13, 11, 1, 13, 12, 1, 13,
                    13, 1, 13, 14, 1, 13, 16, 1, 13, 17, 1, 13, 19, 1, 13, 38, 1, 13, 44,
                    1, 13, 3, 1, 101, 4, 1, 101, 16, 1, 101, 38, 1, 101, 44, 1, 101, 3,
                    1, 4, 38, 1, 4, 44, 1, 4, 0, 1, 98, 3, 1, 98, 4, 1, 98, 7, 1, 98, 8,
                    1, 98, 11, 1, 98, 12, 1, 98, 13, 1, 98, 14, 1, 98, 16, 1, 98, 17, 1,
                    98, 19, 1, 98, 38, 1, 98, 44, 1, 98, 0, 1, 12, 3, 1, 12, 4, 1, 12, 7,
                    1, 12, 8, 1, 12, 11, 1, 12, 12, 1, 12, 13, 1, 12, 14, 1, 12, 16, 1,
                    12, 17, 1, 12, 19, 1, 12, 38, 1, 12, 44, 1, 12, 3, 1, 100, 4, 1, 100,
                    16, 1, 100, 38, 1, 100, 44, 1, 100, 0, 1, 99, 3, 1, 99, 4, 1, 99, 7,
                    1, 99, 8, 1, 99, 11, 1, 99, 12, 1, 99, 13, 1, 99, 14, 1, 99, 16, 1,
                    99, 17, 1, 99, 19, 1, 99, 38, 1, 99, 44, 1, 99, 3, 1, 105, 16, 1,
                    105, 38, 1, 105, 44, 1, 105, 0, 1, 51, 3, 1, 51, 4, 1, 51, 11, 1, 51,
                    13, 1, 51, 16, 1, 51, 38, 1, 51, 44, 1, 51, 0, 1, 52, 3, 1, 52, 4, 1,
                    52, 11, 1, 52, 13, 1, 52, 16, 1, 52, 38, 1, 52, 44, 1, 52, 0, 1, 53,
                    3, 1, 53, 4, 1, 53, 11, 1, 53, 13, 1, 53, 16, 1, 53, 38, 1, 53, 44,
                    1, 53, 3, 1, 8, 4, 1, 8, 16, 1, 8, 38, 1, 8, 44, 1, 8, 3, 1, 7, 4, 1,
                    7, 16, 1, 7, 38, 1, 7, 44, 1, 7, 3, 1, 9, 4, 1, 9, 16, 1, 9, 38, 1,
                    9, 44, 1, 9, 3, 1, 10, 4, 1, 10, 16, 1, 10, 38, 1, 10, 44, 1, 10, 3,
                    1, 11, 4, 1, 11, 16, 1, 11, 38, 1, 11, 44, 1, 11, 3, 1, 102, 4, 1,
                    102, 16, 1, 102, 38, 1, 102, 44, 1, 102, 3, 1, 104, 16, 1, 104, 38,
                    1, 104, 44, 1, 104, 3, 1, 103, 4, 1, 103, 16, 1, 103, 38, 1, 103, 44,
                    1, 103, 3, 1, 50, 38, 1, 50, 3, 1, 48, 38, 1, 48, 44, 1, 48, 3, 1,
                    49, 38, 1, 49, 44, 1, 49, 3, 1, 6, 38, 1, 6, 44, 1, 6, 0, 1, 0, 4, 1,
                    0, 45, 1, 0, 0, 1, 1, 4, 1, 1, 45, 1, 1, 3, 1, 5, 38, 1, 5, 44, 1, 5,
                    0, 1, 73, 4, 1, 73, 45, 1, 73, 0, 1, 169, 11, 1, 169, 13, 1, 169, 38,
                    1, 169, 38, 1, 171, 0, 1, 170, 11, 1, 170, 13, 1, 170, 38, 1, 170, 0,
                    1, 72, 4, 1, 72, 45, 1, 72, 0, 1, 75, 4, 1, 75, 45, 1, 75, 0, 1, 74,
                    4, 1, 74, 45, 1, 74, 0, 1, 62, 4, 1, 62, 45, 1, 62, 0, 1, 166, 1, 1,
                    166, 2, 1, 166, 3, 1, 166, 4, 1, 166, 5, 1, 166, 6, 1, 166, 7, 1,
                    166, 8, 1, 166, 9, 1, 166, 10, 1, 166, 11, 1, 166, 12, 1, 166, 13, 1,
                    166, 14, 1, 166, 15, 1, 166, 16, 1, 166, 17, 1, 166, 18, 1, 166, 19,
                    1, 166, 20, 1, 166, 21, 1, 166, 22, 1, 166, 23, 1, 166, 24, 1, 166,
                    25, 1, 166, 26, 1, 166, 27, 1, 166, 28, 1, 166, 29, 1, 166, 30, 1,
                    166, 31, 1, 166, 32, 1, 166, 33, 1, 166, 34, 1, 166, 35, 1, 166, 36,
                    1, 166, 37, 1, 166, 38, 1, 166, 39, 1, 166, 40, 1, 166, 41, 1, 166,
                    42, 1, 166, 43, 1, 166, 38, 1, 168, 0, 1, 167, 1, 1, 167, 2, 1, 167,
                    3, 1, 167, 4, 1, 167, 5, 1, 167, 6, 1, 167, 7, 1, 167, 8, 1, 167, 9,
                    1, 167, 10, 1, 167, 11, 1, 167, 12, 1, 167, 13, 1, 167, 14, 1, 167,
                    15, 1, 167, 16, 1, 167, 17, 1, 167, 18, 1, 167, 19, 1, 167, 20, 1,
                    167, 21, 1, 167, 22, 1, 167, 23, 1, 167, 24, 1, 167, 25, 1, 167, 26,
                    1, 167, 27, 1, 167, 28, 1, 167, 29, 1, 167, 30, 1, 167, 31, 1, 167,
                    32, 1, 167, 33, 1, 167, 34, 1, 167, 35, 1, 167, 36, 1, 167, 37, 1,
                    167, 38, 1, 167, 39, 1, 167, 40, 1, 167, 41, 1, 167, 42, 1, 167, 43,
                    1, 167, 0, 1, 61, 4, 1, 61, 45, 1, 61, 0, 1, 63, 4, 1, 63, 45, 1, 63,
                    38, 1, 50, 0, 1, 64, 4, 1, 64, 45, 1, 64, 0, 1, 65, 4, 1, 65, 45, 1,
                    65, 0, 1, 66, 4, 1, 66, 45, 1, 66, 0, 1, 67, 4, 1, 67, 45, 1, 67, 0,
                    1, 69, 4, 1, 69, 45, 1, 69, 0, 1, 68, 4, 1, 68, 45, 1, 68, 0, 1, 71,
                    4, 1, 71, 45, 1, 71, 0, 1, 70, 4, 1, 70, 45, 1, 70, 0, 1, 79, 4, 1,
                    79, 45, 1, 79, 0, 1, 78, 4, 1, 78, 45, 1, 78, 0, 1, 81, 4, 1, 81, 45,
                    1, 81, 0, 1, 80, 4, 1, 80, 45, 1, 80, 0, 1, 82, 4, 1, 82, 45, 1, 82,
                    0, 1, 83, 4, 1, 83, 45, 1, 83, 0, 1, 77, 4, 1, 77, 45, 1, 77, 0, 1,
                    76, 4, 1, 76, 45, 1, 76, 0, 1, 84, 4, 1, 84, 45, 1, 84, 0, 1, 85, 4,
                    1, 85, 45, 1, 85, 0, 1, 87, 4, 1, 87, 45, 1, 87, 0, 1, 86, 4, 1, 86,
                    45, 1, 86, 18, 1, 54, 18, 1, 55, 18, 1, 56, 18, 1, 59, 18, 1, 57, 18,
                    1, 58, 0, 1, 92, 4, 1, 92, 45, 1, 92, 18, 1, 60, 0, 1, 91, 4, 1, 91,
                    45, 1, 91, 0, 1, 90, 4, 1, 90, 45, 1, 90, 0, 1, 93, 4, 1, 93, 45, 1,
                    93, 0, 1, 88, 4, 1, 88, 45, 1, 88, 0, 1, 89, 4, 1, 89, 45, 1, 89, 0,
                    1, 94, 4, 1, 94, 45, 1, 94, 0, 1, 95, 4, 1, 95, 45, 1, 95, 45, 1,
                    172, 45, 1, 173,
                ];
                static REDUCE_OFFSETS: &[u32] = &[
                    0, 0, 0, 3, 6, 6, 21, 78, 78, 141, 204, 204, 204, 267, 330, 393, 456,
                    462, 477, 492, 495, 507, 507, 519, 531, 543, 543, 555, 567, 579, 579,
                    591, 603, 603, 666, 678, 681, 693, 693, 756, 819, 819, 819, 819, 882,
                    915, 975, 1038, 1098, 1161, 1221, 1284, 1347, 1347, 1398, 1404, 1437,
                    1443, 1446, 1452, 1458, 1458, 1521, 1524, 1527, 1530, 1533, 1533,
                    1596, 1599, 1599, 1662, 1662, 1725, 1725, 1788, 1788, 1851, 1893,
                    1935, 1935, 1950, 1959, 2001, 2043, 2058, 2100, 2112, 2112, 2112,
                    2136, 2160, 2184, 2199, 2214, 2214, 2229, 2244, 2259, 2274, 2286,
                    2301, 2307, 2316, 2325, 2334, 2343, 2343, 2352, 2361, 2361, 2361,
                    2361, 2370, 2382, 2385, 2397, 2397, 2406, 2406, 2406, 2415, 2415,
                    2424, 2424, 2424, 2433, 2565, 2568, 2700, 2700, 2709, 2709, 2718,
                    2718, 2721, 2721, 2730, 2730, 2739, 2739, 2739, 2748, 2748, 2757,
                    2757, 2766, 2766, 2775, 2775, 2784, 2784, 2793, 2793, 2802, 2802,
                    2811, 2811, 2820, 2820, 2829, 2829, 2838, 2838, 2847, 2847, 2847,
                    2856, 2856, 2865, 2865, 2865, 2874, 2874, 2883, 2883, 2892, 2892,
                    2901, 2901, 2901, 2901, 2904, 2907, 2910, 2910, 2913, 2916, 2916,
                    2919, 2919, 2928, 2931, 2931, 2940, 2949, 2949, 2958, 2958, 2958,
                    2967, 2967, 2976, 2976, 2985, 2994, 2997, 3000, 3000, 3000,
                ];
                let num_rules = 175usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(RULE_NAMES[i] as usize);
                    rules
                        .push(::rusty_lr_core::parser::table::RuleInfo {
                            lhs,
                            len: RULE_LENGTHS[i] as usize,
                        });
                }
                let num_states = 209usize;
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
                                ::rusty_lr_core::parser::table::IntermediateShift::new(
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
                                ::rusty_lr_core::parser::table::IntermediateShift::new(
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
                    let intermediate = ::rusty_lr_core::parser::state::IntermediateState {
                        shift_goto_map_term,
                        shift_goto_map_nonterm,
                        reduce_map,
                        shift_first_terms,
                        chain: None,
                        ruleset: Vec::new(),
                    };
                    state_rows.push(intermediate);
                }
                static CHAIN_STATE_META: &[u16] = &[10, 11, 2, 189, 190, 2, 192, 193, 2];
                static CHAIN_STEPS: &[u16] = &[32768, 17, 18, 38, 18, 38];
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
                    state_rows[state_idx].chain = Some(::rusty_lr_core::parser::state::IntermediateChain {
                        steps,
                        target,
                    });
                }
                static TERM_RANK_OFFSETS: [u16; 209usize] = [
                    0u16, 47u16, 94u16, 141u16, 141u16, 188u16, 235u16, 282u16, 329u16,
                    329u16, 376u16, 423u16, 329u16, 329u16, 329u16, 329u16, 470u16,
                    517u16, 564u16, 564u16, 611u16, 658u16, 705u16, 705u16, 611u16,
                    752u16, 705u16, 705u16, 611u16, 799u16, 705u16, 705u16, 846u16,
                    329u16, 705u16, 705u16, 705u16, 846u16, 329u16, 329u16, 893u16,
                    423u16, 940u16, 329u16, 987u16, 329u16, 329u16, 329u16, 329u16,
                    329u16, 329u16, 329u16, 423u16, 329u16, 1034u16, 987u16, 1081u16,
                    1081u16, 1034u16, 1081u16, 940u16, 329u16, 1128u16, 1175u16, 1222u16,
                    940u16, 940u16, 329u16, 1222u16, 940u16, 329u16, 940u16, 329u16,
                    940u16, 329u16, 940u16, 329u16, 188u16, 1269u16, 1316u16, 188u16,
                    1316u16, 188u16, 1269u16, 188u16, 188u16, 1363u16, 1410u16, 1457u16,
                    1504u16, 1504u16, 1504u16, 1363u16, 1363u16, 1551u16, 1363u16,
                    1363u16, 1363u16, 1363u16, 1363u16, 1363u16, 1598u16, 1316u16,
                    1316u16, 1316u16, 1645u16, 1692u16, 1645u16, 1316u16, 1739u16,
                    1457u16, 1692u16, 1645u16, 1786u16, 1786u16, 1786u16, 1692u16,
                    1645u16, 1457u16, 1692u16, 1645u16, 1692u16, 1645u16, 658u16,
                    1833u16, 1645u16, 1833u16, 1833u16, 1833u16, 1692u16, 1645u16,
                    1692u16, 1645u16, 658u16, 1880u16, 1692u16, 1645u16, 1692u16,
                    1645u16, 658u16, 1692u16, 1645u16, 1692u16, 1645u16, 1833u16,
                    1645u16, 1692u16, 1645u16, 1833u16, 1645u16, 1692u16, 1645u16,
                    1833u16, 1645u16, 1692u16, 1645u16, 1833u16, 1645u16, 1692u16,
                    1645u16, 1927u16, 1645u16, 1692u16, 1645u16, 1457u16, 1692u16,
                    1645u16, 1692u16, 1645u16, 658u16, 1692u16, 1645u16, 1692u16,
                    1645u16, 1833u16, 1645u16, 1692u16, 1645u16, 658u16, 1974u16,
                    2021u16, 940u16, 940u16, 2068u16, 2115u16, 940u16, 2068u16, 2162u16,
                    940u16, 376u16, 1645u16, 940u16, 376u16, 1645u16, 1645u16, 1692u16,
                    1645u16, 658u16, 1692u16, 1645u16, 1692u16, 1645u16, 1692u16,
                    1645u16, 1645u16, 1645u16, 2209u16, 2209u16, 376u16,
                ];
                static TERM_RANKS: [u8; 2256usize] = *b"\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\0\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\x02\xFF\xFF\x03\x04\xFF\xFF\x05\x06\x07\x08\xFF\t\n\xFF\x0B\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0C\xFF\xFF\xFF\xFF\xFF\r\xFF\xFF\0\xFF\xFF\x01\x02\x03\xFF\x04\x05\xFF\xFF\x06\x07\x08\t\xFF\n\x0B\xFF\x0C\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\r\x0E\x0F\x10\x11\x12\x13\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\x01\x02\xFF\xFF\x03\x04\x05\x06\xFF\xFF\x07\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\t\xFF\xFF\0\xFF\xFF\x01\x02\xFF\xFF\x03\x04\x05\xFF\x06\x07\x08\t\xFF\n\x0B\x0C\r\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0E\x0F\x10\x11\x12\x13\x14\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\x01\x02\xFF\xFF\x03\x04\x05\x06\xFF\xFF\x07\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\x02\x03\xFF\xFF\x04\x05\x06\x07\xFF\xFF\x08\t\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0B\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\x02\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\x02\x03\x04\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\x02\x03\xFF\xFF\x04\x05\x06\x07\xFF\xFF\x08\t\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0B\x0C\r\x0E\x0F\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\x02\x03\xFF\xFF\x04\x05\x06\x07\xFF\xFF\x08\t\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x02\x03\x04\x05\x06\x07\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\x02\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\x02\xFF\xFF\x03\x04\xFF\xFF\x05\x06\x07\x08\xFF\t\n\xFF\x0B\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0C\r\x0E\x0F\x10\x11\x12\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\0\xFF\xFF\x01\x02\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\x04\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x06\xFF\xFF\xFF\xFF\xFF\x07\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\0\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\x05\x06\x07\x08\t\xFF\n\x0B\xFF\x0C\r\x0E\xFF\xFF\xFF\xFF\xFF\xFF\x0F\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\x05\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\x10\x11\x12\x13\x14\x15\x16\x17\x18\x19\x1A\x1B\x1C\x1D\x1E\x1F !\"#$%&'()*+\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\x01\x02\xFF\xFF\x03\xFF\x04\xFF\xFF\xFF\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF";
                Tables::from(::rusty_lr_core::parser::table::IntermediateTables {
                        state_rows,
                        rules,
                    })
                    .with_terminal_ranks(&TERM_RANK_OFFSETS, &TERM_RANKS)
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
