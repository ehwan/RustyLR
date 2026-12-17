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

# of terminal classes: 43
# of states: 183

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
64: Directive -> percent start ident semicolon
65: Directive -> percent start error semicolon
66: Directive -> percent tokentype [^semicolon]+ semicolon
67: Directive -> percent tokentype semicolon
68: Directive -> percent userdata [^semicolon]+ semicolon
69: Directive -> percent userdata semicolon
70: Directive -> percent left IdentOrLiteral+ semicolon
71: Directive -> percent left error semicolon
72: Directive -> percent right IdentOrLiteral+ semicolon
73: Directive -> percent right error semicolon
74: Directive -> percent precedence IdentOrLiteral+ semicolon
75: Directive -> percent precedence error semicolon
76: Directive -> percent errortype [^semicolon]+ semicolon
77: Directive -> percent errortype semicolon
78: Directive -> percent moduleprefix [^semicolon]+ semicolon
79: Directive -> percent moduleprefix semicolon
80: Directive -> percent glr semicolon
81: Directive -> percent glr error semicolon
82: Directive -> percent lalr semicolon
83: Directive -> percent lalr error semicolon
84: Directive -> percent nooptim semicolon
85: Directive -> percent nooptim error semicolon
86: Directive -> percent location [^semicolon]+ semicolon
87: Directive -> percent location semicolon
88: Directive -> percent allow ident semicolon
89: Directive -> percent allow ident lparen AllowTarget rparen semicolon
90: Directive -> percent allow ident lparen error rparen semicolon
91: Directive -> percent allow error semicolon
92: Directive -> percent error semicolon
93: GrammarLine -> Rule
94: GrammarLine -> Directive
95: Grammar -> GrammarLine+
96: MappedSymbol+ -> MappedSymbol
97: MappedSymbol+ -> MappedSymbol+ MappedSymbol
98: MappedSymbol* -> MappedSymbol+
99: MappedSymbol* ->
100: PrecDef+ -> PrecDef
101: PrecDef+ -> PrecDef+ PrecDef
102: PrecDef* -> PrecDef+
103: PrecDef* ->
104: caret? -> caret
105: caret? ->
106: TerminalSetItem+ -> TerminalSetItem
107: TerminalSetItem+ -> TerminalSetItem+ TerminalSetItem
108: TerminalSetItem* -> TerminalSetItem+
109: TerminalSetItem* ->
110: Pattern+ -> Pattern
111: Pattern+ -> Pattern+ Pattern
112: Pattern* -> Pattern+
113: Pattern* ->
114: $sep(Pattern*, pipe, +) -> Pattern*
115: $sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +) pipe Pattern*
116: comma? -> comma
117: comma? ->
118: question? -> question
119: question? ->
120: [^semicolon] -> ident
121: [^semicolon] -> colon
122: [^semicolon] -> pipe
123: [^semicolon] -> percent
124: [^semicolon] -> equal
125: [^semicolon] -> plus
126: [^semicolon] -> star
127: [^semicolon] -> question
128: [^semicolon] -> caret
129: [^semicolon] -> minus
130: [^semicolon] -> exclamation
131: [^semicolon] -> dot
132: [^semicolon] -> dollar
133: [^semicolon] -> comma
134: [^semicolon] -> int_literal
135: [^semicolon] -> byte_literal
136: [^semicolon] -> byte_str_literal
137: [^semicolon] -> char_literal
138: [^semicolon] -> str_literal
139: [^semicolon] -> [other_literal, <Others>]
140: [^semicolon] -> parengroup
141: [^semicolon] -> bracegroup
142: [^semicolon] -> lparen
143: [^semicolon] -> rparen
144: [^semicolon] -> lbracket
145: [^semicolon] -> rbracket
146: [^semicolon] -> left
147: [^semicolon] -> right
148: [^semicolon] -> token
149: [^semicolon] -> start
150: [^semicolon] -> tokentype
151: [^semicolon] -> userdata
152: [^semicolon] -> errortype
153: [^semicolon] -> moduleprefix
154: [^semicolon] -> lalr
155: [^semicolon] -> glr
156: [^semicolon] -> prec
157: [^semicolon] -> precedence
158: [^semicolon] -> nooptim
159: [^semicolon] -> dprec
160: [^semicolon] -> location
161: [^semicolon] -> allow
162: [^semicolon]+ -> [^semicolon]
163: [^semicolon]+ -> [^semicolon]+ [^semicolon]
164: IdentOrLiteral+ -> IdentOrLiteral
165: IdentOrLiteral+ -> IdentOrLiteral+ IdentOrLiteral
166: GrammarLine+ -> GrammarLine
167: GrammarLine+ -> GrammarLine+ GrammarLine
168: Augmented -> VirtualStart(0) Grammar eof

*/
// =============================Generated Codes Begin==============================
#[allow(non_camel_case_types, dead_code)]
pub type GrammarContext =
    ::rusty_lr_core::parser::deterministic::Context<Parser, Data, GrammarExtracter, u8>;
#[allow(non_camel_case_types, dead_code)]
pub type Rule = ::rusty_lr_core::production::Production<TerminalClasses, NonTerminals>;
#[allow(non_camel_case_types, dead_code)]
pub type Tables =
    ::rusty_lr_core::parser::table::SparseFlatTables<TerminalClasses, NonTerminals, u8, u8>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr_core::parser::deterministic::ParseError<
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
    start,
    tokentype,
    userdata,
    errortype,
    moduleprefix,
    lalr,
    glr,
    prec,
    precedence,
    nooptim,
    dprec,
    location,
    allow,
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
            value < 46usize,
            "Terminal class index {} is out of bounds (max {})",
            value,
            46usize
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
            TerminalClasses::start => "start",
            TerminalClasses::tokentype => "tokentype",
            TerminalClasses::userdata => "userdata",
            TerminalClasses::errortype => "errortype",
            TerminalClasses::moduleprefix => "moduleprefix",
            TerminalClasses::lalr => "lalr",
            TerminalClasses::glr => "glr",
            TerminalClasses::prec => "prec",
            TerminalClasses::precedence => "precedence",
            TerminalClasses::nooptim => "nooptim",
            TerminalClasses::dprec => "dprec",
            TerminalClasses::location => "location",
            TerminalClasses::allow => "allow",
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
            Lexed::Start(_) => TerminalClasses::start,
            Lexed::TokenType(_) => TerminalClasses::tokentype,
            Lexed::UserData(_) => TerminalClasses::userdata,
            Lexed::ErrorType(_) => TerminalClasses::errortype,
            Lexed::ModulePrefix(_) => TerminalClasses::moduleprefix,
            Lexed::Lalr(_) => TerminalClasses::lalr,
            Lexed::Glr(_) => TerminalClasses::glr,
            Lexed::Prec(_) => TerminalClasses::prec,
            Lexed::Precedence(_) => TerminalClasses::precedence,
            Lexed::NoOptim(_) => TerminalClasses::nooptim,
            Lexed::DPrec(_) => TerminalClasses::dprec,
            Lexed::Location(_) => TerminalClasses::location,
            Lexed::Allow(_) => TerminalClasses::allow,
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
    _MappedSymbolPlus16,
    _MappedSymbolStar17,
    _PrecDefPlus18,
    _PrecDefStar19,
    _caretQuestion20,
    _TerminalSetItemPlus21,
    _TerminalSetItemStar22,
    _PatternPlus23,
    _PatternStar24,
    __PatternStar24SepPlus25,
    _commaQuestion26,
    _questionQuestion27,
    _TermSet28,
    __TermSet28Plus29,
    _IdentOrLiteralPlus30,
    _GrammarLinePlus31,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 32usize,
            "Non-terminal index {} is out of bounds (max {})",
            value,
            32usize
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
            NonTerminals::_MappedSymbolPlus16 => "MappedSymbol+",
            NonTerminals::_MappedSymbolStar17 => "MappedSymbol*",
            NonTerminals::_PrecDefPlus18 => "PrecDef+",
            NonTerminals::_PrecDefStar19 => "PrecDef*",
            NonTerminals::_caretQuestion20 => "caret?",
            NonTerminals::_TerminalSetItemPlus21 => "TerminalSetItem+",
            NonTerminals::_TerminalSetItemStar22 => "TerminalSetItem*",
            NonTerminals::_PatternPlus23 => "Pattern+",
            NonTerminals::_PatternStar24 => "Pattern*",
            NonTerminals::__PatternStar24SepPlus25 => "$sep(Pattern*, pipe, +)",
            NonTerminals::_commaQuestion26 => "comma?",
            NonTerminals::_questionQuestion27 => "question?",
            NonTerminals::_TermSet28 => "[^semicolon]",
            NonTerminals::__TermSet28Plus29 => "[^semicolon]+",
            NonTerminals::_IdentOrLiteralPlus30 => "IdentOrLiteral+",
            NonTerminals::_GrammarLinePlus31 => "GrammarLine+",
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
            NonTerminals::_MappedSymbolPlus16 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_MappedSymbolStar17 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_PrecDefPlus18 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_PrecDefStar19 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_caretQuestion20 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_TerminalSetItemPlus21 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TerminalSetItemStar22 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_PatternPlus23 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_PatternStar24 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::__PatternStar24SepPlus25 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_commaQuestion26 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_questionQuestion27 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_TermSet28 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::__TermSet28Plus29 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_IdentOrLiteralPlus30 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_GrammarLinePlus31 => {
                Some(::rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
    ///Directive -> percent start ident semicolon
    #[inline]
    fn reduce_Directive_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_12(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_13(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_14(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_15(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_16(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_17(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_18(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    ///Directive -> percent glr semicolon
    #[inline]
    fn reduce_Directive_19(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut glr = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        {
            data.glr = true;
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent glr error semicolon
    #[inline]
    fn reduce_Directive_20(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#glr-parser-generation"
                        .to_string(),
                    location: __rustylr_location_error,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
    ///Directive -> percent nooptim semicolon
    #[inline]
    fn reduce_Directive_23(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        {
            data.no_optim = true;
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///Directive -> percent nooptim error semicolon
    #[inline]
    fn reduce_Directive_24(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#no-optimization"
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
        shift: &mut bool,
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
        shift: &mut bool,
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
    ///Directive -> percent allow ident semicolon
    #[inline]
    fn reduce_Directive_27(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_28(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_29(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_30(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce_Directive_31(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
        shift: &mut bool,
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
    ///MappedSymbol* -> MappedSymbol+
    #[inline]
    fn reduce__MappedSymbolStar17_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
        shift: &mut bool,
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
    ///PrecDef* -> PrecDef+
    #[inline]
    fn reduce__PrecDefStar19_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
        shift: &mut bool,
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
    ///caret? ->
    #[inline]
    fn reduce__caretQuestion20_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    ///TerminalSetItem* -> TerminalSetItem+
    #[inline]
    fn reduce__TerminalSetItemStar22_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
        shift: &mut bool,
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
    fn reduce__PatternPlus23_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__PatternPlus23_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut Ap = match __data_stack.pop().unwrap() {
            Data::__variant16(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            Ap.push(A);
            Ap
        };
        if __push_data {
            __data_stack.push(Self::__variant16(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern* -> Pattern+
    #[inline]
    fn reduce__PatternStar24_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
        shift: &mut bool,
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
    ///question? ->
    #[inline]
    fn reduce__questionQuestion27_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<Location>,
        __push_data: bool,
        shift: &mut bool,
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
        shift: &mut bool,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            93usize => {
                Self::reduce_GrammarLine_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            98usize => {
                Self::reduce__MappedSymbolStar17_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            99usize => {
                Self::reduce__MappedSymbolStar17_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            102usize => {
                Self::reduce__PrecDefStar19_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            103usize => {
                Self::reduce__PrecDefStar19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            105usize => {
                Self::reduce__caretQuestion20_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            108usize => {
                Self::reduce__TerminalSetItemStar22_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce__TerminalSetItemStar22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce__PatternPlus23_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            111usize => {
                Self::reduce__PatternPlus23_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            112usize => {
                Self::reduce__PatternStar24_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            113usize => {
                Self::reduce__PatternStar24_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            119usize => {
                Self::reduce__questionQuestion27_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            117usize => {
                data_stack.push(Self::Empty);
                Ok(())
            }
            95usize | 116usize => {
                if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            _ => {
                unreachable!("Invalid Rule: {}", rule_index);
            }
        }
    }
    #[inline]
    fn fold_init(data_stack: &mut Vec<Self>, rule_index: usize) {
        match rule_index {
            96usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant6(val) => *val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant12(__res));
            }
            100usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => *val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant13(__res));
            }
            104usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant14(__res));
            }
            106usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant7(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant15(__res));
            }
            114usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant16(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant17(__res));
            }
            118usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant14(__res));
            }
            162usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant18(__res));
            }
            164usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant10(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant19(__res));
            }
            _ => unreachable!("Invalid fold_init rule: {}", rule_index),
        }
    }
    #[inline]
    fn fold_append(data_stack: &mut Vec<Self>, rule_index: usize, pop_extra: usize) {
        match rule_index {
            97usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant6(val) => *val,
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
            101usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant13(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            107usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant7(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant15(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            115usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant16(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant17(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            163usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant18(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            165usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant10(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant19(__vec) => __vec.push(__elem),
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
    const HAS_CHAINS: bool = true;
    const HAS_FOLDS: bool = true;
    const HAS_EMPTY_LOOP_FOLDS: bool = true;
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                static RULE_NAMES: &[u32] = &[
                    0, 0, 1, 1, 2, 2, 3, 4, 4, 4, 4, 4, 5, 5, 5, 6, 6, 6, 6, 6, 6, 6, 6,
                    6, 7, 7, 7, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8,
                    8, 8, 9, 9, 9, 10, 10, 10, 11, 11, 11, 11, 11, 11, 11, 12, 12, 12,
                    12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
                    12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 13, 13, 14, 15, 15,
                    16, 16, 17, 17, 18, 18, 19, 19, 20, 20, 21, 21, 22, 22, 23, 23, 24,
                    24, 25, 25, 26, 26, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27,
                    27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27,
                    27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 28, 28, 29, 29,
                    30, 30, 31,
                ];
                static RULE_LENGTHS: &[u32] = &[
                    5, 6, 1, 0, 3, 1, 3, 3, 3, 3, 3, 2, 1, 3, 3, 1, 3, 3, 1, 3, 3, 1, 3,
                    3, 4, 4, 1, 1, 2, 3, 2, 3, 2, 3, 2, 1, 3, 3, 1, 1, 1, 1, 3, 8, 10,
                    10, 8, 9, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 3, 3, 1, 5, 4, 4, 4, 4, 4, 3,
                    4, 3, 4, 4, 4, 4, 4, 4, 4, 3, 4, 3, 3, 4, 3, 4, 3, 4, 4, 3, 4, 7, 7,
                    4, 3, 1, 1, 1, 1, 2, 1, 0, 1, 2, 1, 0, 1, 0, 1, 2, 1, 0, 1, 2, 1, 0,
                    1, 3, 1, 0, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 2, 1, 2, 1, 2, 3,
                ];
                static SHIFT_TERM_DATA: &[u32] = &[
                    2147516461, 2147549184, 3211268, 2147581967, 163842, 2147680256,
                    294919, 327688, 2147876875, 2147909644, 2147942413, 2147975182,
                    524305, 557075, 229381, 2147745792, 294919, 327688, 2147876875,
                    2147909644, 2147942413, 2147975182, 524305, 557075, 2149777451,
                    2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413,
                    2147975182, 524305, 557075, 2147745792, 294919, 327688, 2147876875,
                    2147909644, 2147942413, 2147975182, 524305, 557075, 2148761643,
                    2148073478, 2148106240, 2148237323, 2148368397, 2148499499, 655402,
                    2148171776, 2148204587, 786474, 2148302859, 2148335659, 917546,
                    2148433933, 2148466731, 1048596, 2148106240, 2148237323, 2148368397,
                    1146900, 1245193, 2148859942, 1441831, 1507368, 1572905, 1605674,
                    2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413,
                    2147975182, 524305, 557075, 1310738, 2148859942, 1441831, 1507368,
                    1572905, 1605674, 1409064, 1474600, 1540136, 2147745792, 294919,
                    327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305,
                    557075, 2148859942, 1441831, 1507368, 1572905, 2147745792, 294919,
                    327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305,
                    557075, 2148859942, 1441831, 1507368, 1572905, 1605674, 1769475,
                    1802258, 2147745792, 294919, 327688, 2147876875, 2147909644,
                    2147942413, 2147975182, 524305, 557075, 1867785, 2148859942, 1441831,
                    1507368, 1572905, 1605674, 2149646379, 1900582, 1998887, 2149580843,
                    2149417000, 1966098, 2149515304, 2064402, 2129938, 2195474, 2261010,
                    2148859942, 1441831, 1507368, 1572905, 1605674, 2392067, 3080229,
                    2150596651, 2147680256, 294919, 327688, 2147876875, 2147909644,
                    2147942413, 2147975182, 524305, 557075, 2148859942, 1441831, 1507368,
                    1572905, 1605674, 2147680256, 294919, 327688, 2147876875, 2147909644,
                    2147942413, 2147975182, 524305, 557075, 2555908, 2588703, 2785314,
                    2150367275, 2150105088, 2150137867, 2150170637, 2150203435,
                    2150301706, 2150334507, 2555908, 2150465552, 2150498347, 3145765,
                    3244053, 3407894, 3571735, 3801112, 3964953, 4096026, 4227099,
                    4358172, 2151972893, 2152103966, 4751392, 4915233, 2152529955,
                    5177380, 2153283627, 2150105088, 2150137867, 2150170637, 2150760491,
                    3309605, 2150105088, 2150137867, 2150170637, 3375141, 2150105088,
                    2150137867, 2150170637, 2150924331, 3473445, 2150105088, 2150137867,
                    2150170637, 3538981, 2151088128, 2151219243, 2151153664, 2151153665,
                    2151153666, 2151153667, 2151153668, 2151153669, 2151153670,
                    2151153671, 2151153672, 2151153673, 2151153674, 2151153675,
                    2151153676, 2151153677, 2151153678, 2151153679, 2151153680,
                    2151153681, 2151153682, 2151153683, 2151153684, 2151153685,
                    2151153686, 2151153687, 2151153688, 2151153689, 2151153690,
                    2151153691, 2151153692, 2151153693, 2151153694, 2151153695,
                    2151153696, 2151153697, 2151153698, 2151153699, 2151153700, 3637285,
                    2151153702, 2151153703, 2151153704, 2151153705, 2151153706,
                    2151153664, 2151153665, 2151153666, 2151153667, 2151153668,
                    2151153669, 2151153670, 2151153671, 2151153672, 2151153673,
                    2151153674, 2151153675, 2151153676, 2151153677, 2151153678,
                    2151153679, 2151153680, 2151153681, 2151153682, 2151153683,
                    2151153684, 2151153685, 2151153686, 2151153687, 2151153688,
                    2151153689, 2151153690, 2151153691, 2151153692, 2151153693,
                    2151153694, 2151153695, 2151153696, 2151153697, 2151153698,
                    2151153699, 2151153700, 3702821, 2151153702, 2151153703, 2151153704,
                    2151153705, 2151153706, 3768357, 2151317504, 2151383083, 3866661,
                    3932197, 2151514112, 2151514113, 2151514114, 2151514115, 2151514116,
                    2151514117, 2151514118, 2151514119, 2151514120, 2151514121,
                    2151514122, 2151514123, 2151514124, 2151514125, 2151514126,
                    2151514127, 2151514128, 2151514129, 2151514130, 2151514131,
                    2151514132, 2151514133, 2151514134, 2151514135, 2151514136,
                    2151514137, 2151514138, 2151514139, 2151514140, 2151514141,
                    2151514142, 2151514143, 2151514144, 2151514145, 2151514146,
                    2151514147, 2151514148, 3997733, 2151514150, 2151514151, 2151514152,
                    2151514153, 2151514154, 2151514112, 2151514113, 2151514114,
                    2151514115, 2151514116, 2151514117, 2151514118, 2151514119,
                    2151514120, 2151514121, 2151514122, 2151514123, 2151514124,
                    2151514125, 2151514126, 2151514127, 2151514128, 2151514129,
                    2151514130, 2151514131, 2151514132, 2151514133, 2151514134,
                    2151514135, 2151514136, 2151514137, 2151514138, 2151514139,
                    2151514140, 2151514141, 2151514142, 2151514143, 2151514144,
                    2151514145, 2151514146, 2151514147, 2151514148, 4063269, 2151514150,
                    2151514151, 2151514152, 2151514153, 2151514154, 2151645184,
                    2151645185, 2151645186, 2151645187, 2151645188, 2151645189,
                    2151645190, 2151645191, 2151645192, 2151645193, 2151645194,
                    2151645195, 2151645196, 2151645197, 2151645198, 2151645199,
                    2151645200, 2151645201, 2151645202, 2151645203, 2151645204,
                    2151645205, 2151645206, 2151645207, 2151645208, 2151645209,
                    2151645210, 2151645211, 2151645212, 2151645213, 2151645214,
                    2151645215, 2151645216, 2151645217, 2151645218, 2151645219,
                    2151645220, 4128805, 2151645222, 2151645223, 2151645224, 2151645225,
                    2151645226, 2151645184, 2151645185, 2151645186, 2151645187,
                    2151645188, 2151645189, 2151645190, 2151645191, 2151645192,
                    2151645193, 2151645194, 2151645195, 2151645196, 2151645197,
                    2151645198, 2151645199, 2151645200, 2151645201, 2151645202,
                    2151645203, 2151645204, 2151645205, 2151645206, 2151645207,
                    2151645208, 2151645209, 2151645210, 2151645211, 2151645212,
                    2151645213, 2151645214, 2151645215, 2151645216, 2151645217,
                    2151645218, 2151645219, 2151645220, 4194341, 2151645222, 2151645223,
                    2151645224, 2151645225, 2151645226, 2151776256, 2151776257,
                    2151776258, 2151776259, 2151776260, 2151776261, 2151776262,
                    2151776263, 2151776264, 2151776265, 2151776266, 2151776267,
                    2151776268, 2151776269, 2151776270, 2151776271, 2151776272,
                    2151776273, 2151776274, 2151776275, 2151776276, 2151776277,
                    2151776278, 2151776279, 2151776280, 2151776281, 2151776282,
                    2151776283, 2151776284, 2151776285, 2151776286, 2151776287,
                    2151776288, 2151776289, 2151776290, 2151776291, 2151776292, 4259877,
                    2151776294, 2151776295, 2151776296, 2151776297, 2151776298,
                    2151776256, 2151776257, 2151776258, 2151776259, 2151776260,
                    2151776261, 2151776262, 2151776263, 2151776264, 2151776265,
                    2151776266, 2151776267, 2151776268, 2151776269, 2151776270,
                    2151776271, 2151776272, 2151776273, 2151776274, 2151776275,
                    2151776276, 2151776277, 2151776278, 2151776279, 2151776280,
                    2151776281, 2151776282, 2151776283, 2151776284, 2151776285,
                    2151776286, 2151776287, 2151776288, 2151776289, 2151776290,
                    2151776291, 2151776292, 4325413, 2151776294, 2151776295, 2151776296,
                    2151776297, 2151776298, 2151907328, 2151907329, 2151907330,
                    2151907331, 2151907332, 2151907333, 2151907334, 2151907335,
                    2151907336, 2151907337, 2151907338, 2151907339, 2151907340,
                    2151907341, 2151907342, 2151907343, 2151907344, 2151907345,
                    2151907346, 2151907347, 2151907348, 2151907349, 2151907350,
                    2151907351, 2151907352, 2151907353, 2151907354, 2151907355,
                    2151907356, 2151907357, 2151907358, 2151907359, 2151907360,
                    2151907361, 2151907362, 2151907363, 2151907364, 4390949, 2151907366,
                    2151907367, 2151907368, 2151907369, 2151907370, 2151907328,
                    2151907329, 2151907330, 2151907331, 2151907332, 2151907333,
                    2151907334, 2151907335, 2151907336, 2151907337, 2151907338,
                    2151907339, 2151907340, 2151907341, 2151907342, 2151907343,
                    2151907344, 2151907345, 2151907346, 2151907347, 2151907348,
                    2151907349, 2151907350, 2151907351, 2151907352, 2151907353,
                    2151907354, 2151907355, 2151907356, 2151907357, 2151907358,
                    2151907359, 2151907360, 2151907361, 2151907362, 2151907363,
                    2151907364, 4456485, 2151907366, 2151907367, 2151907368, 2151907369,
                    2151907370, 4522021, 2152038443, 4587557, 4653093, 2152169515,
                    4718629, 2150105088, 2150137867, 2150170637, 2152267819, 4816933,
                    2150105088, 2150137867, 2150170637, 4882469, 4948005, 2152464427,
                    5013541, 2152595456, 2152595457, 2152595458, 2152595459, 2152595460,
                    2152595461, 2152595462, 2152595463, 2152595464, 2152595465,
                    2152595466, 2152595467, 2152595468, 2152595469, 2152595470,
                    2152595471, 2152595472, 2152595473, 2152595474, 2152595475,
                    2152595476, 2152595477, 2152595478, 2152595479, 2152595480,
                    2152595481, 2152595482, 2152595483, 2152595484, 2152595485,
                    2152595486, 2152595487, 2152595488, 2152595489, 2152595490,
                    2152595491, 2152595492, 5079077, 2152595494, 2152595495, 2152595496,
                    2152595497, 2152595498, 2152595456, 2152595457, 2152595458,
                    2152595459, 2152595460, 2152595461, 2152595462, 2152595463,
                    2152595464, 2152595465, 2152595466, 2152595467, 2152595468,
                    2152595469, 2152595470, 2152595471, 2152595472, 2152595473,
                    2152595474, 2152595475, 2152595476, 2152595477, 2152595478,
                    2152595479, 2152595480, 2152595481, 2152595482, 2152595483,
                    2152595484, 2152595485, 2152595486, 2152595487, 2152595488,
                    2152595489, 2152595490, 2152595491, 2152595492, 5144613, 2152595494,
                    2152595495, 2152595496, 2152595497, 2152595498, 2152693760,
                    2153218091, 5242897, 5701669, 2152759296, 294919, 5308424,
                    2152824843, 2152923149, 557075, 2153021483, 5373994, 2152890379,
                    5472298, 2152988685, 5767205, 5832741, 2153414700, 2147549184,
                    3211268,
                ];
                static SHIFT_TERM_OFFSETS: &[u32] = &[
                    0, 1, 3, 4, 4, 5, 14, 15, 25, 25, 25, 25, 34, 34, 34, 34, 34, 44, 45,
                    49, 50, 52, 52, 52, 53, 55, 55, 55, 56, 58, 58, 58, 59, 59, 62, 63,
                    63, 63, 69, 78, 79, 79, 84, 85, 85, 86, 86, 87, 87, 87, 96, 100, 109,
                    114, 116, 125, 125, 132, 135, 136, 137, 137, 138, 139, 139, 140, 140,
                    141, 141, 142, 142, 142, 147, 150, 159, 159, 164, 173, 174, 177, 181,
                    181, 181, 181, 181, 181, 183, 183, 183, 183, 184, 186, 186, 186, 186,
                    186, 187, 187, 187, 202, 206, 207, 207, 211, 211, 215, 216, 216, 220,
                    220, 222, 265, 265, 308, 308, 309, 309, 311, 312, 312, 313, 313, 356,
                    356, 399, 399, 442, 442, 485, 485, 528, 528, 571, 571, 614, 614, 657,
                    657, 659, 659, 660, 660, 662, 662, 663, 663, 667, 668, 668, 672, 672,
                    674, 674, 675, 675, 718, 718, 761, 761, 763, 765, 772, 772, 772, 773,
                    774, 774, 775, 776, 776, 776, 776, 776, 776, 776, 776, 777, 777, 778,
                    778, 778, 779, 779, 781,
                ];
                static SHIFT_NONTERM_DATA: &[u32] = &[
                    2153349120, 5963788, 5963789, 2153381902, 2153447454, 2147614721,
                    2149842946, 2150662147, 2149974021, 2148663303, 2149941256,
                    2149974031, 2150006800, 2148663303, 2149810184, 2148663303,
                    2148696072, 2148663303, 2148827144, 2149154838, 2149220375,
                    2149220376, 2148073491, 2148564998, 2148565012, 2148597781,
                    2148564998, 2148663303, 2149318664, 2148663303, 2149122056,
                    2148663303, 2149187592, 2148663303, 2148827144, 2149154838,
                    2149220375, 2149711897, 2149416986, 2149515290, 2149908483,
                    2149974021, 2148663303, 2149941256, 2149974031, 2150006800,
                    2149974021, 2148663303, 2149941256, 2150400004, 2150400017,
                    2150432786, 2150236170, 2150400004, 2150531081, 2150825994,
                    2150826013, 2150825994, 2150989834, 2150989853, 2150989834,
                    2151153691, 2151153692, 2151153691, 2151514139, 2151514140,
                    2151514139, 2151645211, 2151645212, 2151645211, 2151776283,
                    2151776284, 2151776283, 2151907355, 2151907356, 2151907355,
                    2152333322, 2152333341, 2152333322, 2152595483, 2152595484,
                    2152595483, 2153086983, 2153119755, 2153349120, 5963788, 5963789,
                ];
                static SHIFT_NONTERM_OFFSETS: &[u32] = &[
                    0, 0, 5, 6, 6, 6, 13, 13, 15, 15, 15, 15, 17, 17, 17, 17, 17, 22, 23,
                    26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 27, 27,
                    27, 27, 27, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 31, 31, 33,
                    33, 33, 37, 37, 38, 38, 39, 39, 39, 40, 40, 40, 40, 40, 40, 40, 40,
                    40, 40, 40, 40, 46, 46, 46, 49, 52, 52, 53, 53, 53, 53, 53, 53, 53,
                    53, 53, 53, 54, 55, 55, 55, 55, 55, 55, 55, 55, 55, 57, 57, 57, 58,
                    58, 60, 60, 60, 61, 61, 61, 63, 63, 64, 64, 64, 64, 64, 64, 64, 64,
                    64, 66, 66, 67, 67, 69, 69, 70, 70, 72, 72, 73, 73, 75, 75, 76, 76,
                    76, 76, 76, 76, 76, 76, 76, 76, 78, 78, 78, 79, 79, 79, 79, 79, 79,
                    81, 81, 82, 82, 82, 82, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84,
                    84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 84, 87,
                ];
                static REDUCE_DATA: &[u32] = &[
                    2, 1, 3, 2, 1, 2, 3, 1, 99, 4, 1, 99, 16, 1, 99, 37, 1, 99, 43, 1,
                    99, 0, 1, 27, 3, 1, 27, 4, 1, 27, 7, 1, 27, 8, 1, 27, 11, 1, 27, 12,
                    1, 27, 13, 1, 27, 14, 1, 27, 16, 1, 27, 17, 1, 27, 19, 1, 27, 37, 1,
                    27, 38, 1, 27, 39, 1, 27, 40, 1, 27, 41, 1, 27, 42, 1, 27, 43, 1, 27,
                    0, 1, 27, 3, 1, 27, 4, 1, 27, 7, 1, 27, 8, 1, 27, 9, 1, 27, 11, 1,
                    27, 12, 1, 27, 13, 1, 27, 14, 1, 27, 16, 1, 27, 17, 1, 27, 18, 1, 27,
                    19, 1, 27, 37, 1, 27, 38, 1, 27, 39, 1, 27, 40, 1, 27, 41, 1, 27, 42,
                    1, 27, 43, 1, 27, 0, 1, 26, 3, 1, 26, 4, 1, 26, 7, 1, 26, 8, 1, 26,
                    9, 1, 26, 11, 1, 26, 12, 1, 26, 13, 1, 26, 14, 1, 26, 16, 1, 26, 17,
                    1, 26, 18, 1, 26, 19, 1, 26, 37, 1, 26, 38, 1, 26, 39, 1, 26, 40, 1,
                    26, 41, 1, 26, 42, 1, 26, 43, 1, 26, 0, 1, 38, 3, 1, 38, 4, 1, 38, 7,
                    1, 38, 8, 1, 38, 9, 1, 38, 11, 1, 38, 12, 1, 38, 13, 1, 38, 14, 1,
                    38, 16, 1, 38, 17, 1, 38, 18, 1, 38, 19, 1, 38, 37, 1, 38, 38, 1, 38,
                    39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38, 43, 1, 38, 0, 1, 39, 3,
                    1, 39, 4, 1, 39, 7, 1, 39, 8, 1, 39, 9, 1, 39, 11, 1, 39, 12, 1, 39,
                    13, 1, 39, 14, 1, 39, 16, 1, 39, 17, 1, 39, 18, 1, 39, 19, 1, 39, 37,
                    1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1,
                    39, 0, 1, 40, 3, 1, 40, 4, 1, 40, 7, 1, 40, 8, 1, 40, 9, 1, 40, 11,
                    1, 40, 12, 1, 40, 13, 1, 40, 14, 1, 40, 16, 1, 40, 17, 1, 40, 18, 1,
                    40, 19, 1, 40, 37, 1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40,
                    42, 1, 40, 43, 1, 40, 0, 1, 41, 3, 1, 41, 4, 1, 41, 7, 1, 41, 8, 1,
                    41, 9, 1, 41, 11, 1, 41, 12, 1, 41, 13, 1, 41, 14, 1, 41, 16, 1, 41,
                    17, 1, 41, 18, 1, 41, 19, 1, 41, 37, 1, 41, 38, 1, 41, 39, 1, 41, 40,
                    1, 41, 41, 1, 41, 42, 1, 41, 43, 1, 41, 3, 1, 113, 18, 1, 113, 0, 1,
                    105, 11, 1, 105, 13, 1, 105, 20, 1, 105, 43, 1, 105, 20, 1, 109, 0,
                    1, 15, 11, 1, 15, 13, 1, 15, 20, 1, 15, 0, 1, 16, 11, 1, 16, 13, 1,
                    16, 20, 1, 16, 0, 1, 17, 11, 1, 17, 13, 1, 17, 20, 1, 17, 0, 1, 21,
                    11, 1, 21, 13, 1, 21, 20, 1, 21, 0, 1, 22, 11, 1, 22, 13, 1, 22, 20,
                    1, 22, 0, 1, 23, 11, 1, 23, 13, 1, 23, 20, 1, 23, 0, 1, 18, 11, 1,
                    18, 13, 1, 18, 20, 1, 18, 0, 1, 19, 11, 1, 19, 13, 1, 19, 20, 1, 19,
                    0, 1, 20, 11, 1, 20, 13, 1, 20, 20, 1, 20, 0, 1, 25, 3, 1, 25, 4, 1,
                    25, 7, 1, 25, 8, 1, 25, 9, 1, 25, 11, 1, 25, 12, 1, 25, 13, 1, 25,
                    14, 1, 25, 16, 1, 25, 17, 1, 25, 18, 1, 25, 19, 1, 25, 37, 1, 25, 38,
                    1, 25, 39, 1, 25, 40, 1, 25, 41, 1, 25, 42, 1, 25, 43, 1, 25, 20, 1,
                    108, 0, 1, 24, 3, 1, 24, 4, 1, 24, 7, 1, 24, 8, 1, 24, 9, 1, 24, 11,
                    1, 24, 12, 1, 24, 13, 1, 24, 14, 1, 24, 16, 1, 24, 17, 1, 24, 18, 1,
                    24, 19, 1, 24, 37, 1, 24, 38, 1, 24, 39, 1, 24, 40, 1, 24, 41, 1, 24,
                    42, 1, 24, 43, 1, 24, 0, 1, 35, 3, 1, 35, 4, 1, 35, 7, 1, 35, 8, 1,
                    35, 9, 1, 35, 11, 1, 35, 12, 1, 35, 13, 1, 35, 14, 1, 35, 16, 1, 35,
                    17, 1, 35, 18, 1, 35, 19, 1, 35, 37, 1, 35, 38, 1, 35, 39, 1, 35, 40,
                    1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 0, 1, 37, 3, 1, 37, 4, 1, 37,
                    7, 1, 37, 8, 1, 37, 9, 1, 37, 11, 1, 37, 12, 1, 37, 13, 1, 37, 14, 1,
                    37, 16, 1, 37, 17, 1, 37, 18, 1, 37, 19, 1, 37, 37, 1, 37, 38, 1, 37,
                    39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 0, 1, 110, 3,
                    1, 110, 7, 1, 110, 8, 1, 110, 11, 1, 110, 12, 1, 110, 13, 1, 110, 14,
                    1, 110, 17, 1, 110, 18, 1, 110, 19, 1, 110, 0, 1, 28, 3, 1, 28, 4, 1,
                    28, 7, 1, 28, 8, 1, 28, 9, 1, 28, 11, 1, 28, 12, 1, 28, 13, 1, 28,
                    14, 1, 28, 16, 1, 28, 17, 1, 28, 18, 1, 28, 19, 1, 28, 37, 1, 28, 38,
                    1, 28, 39, 1, 28, 41, 1, 28, 42, 1, 28, 43, 1, 28, 0, 1, 29, 3, 1,
                    29, 4, 1, 29, 7, 1, 29, 8, 1, 29, 9, 1, 29, 11, 1, 29, 12, 1, 29, 13,
                    1, 29, 14, 1, 29, 16, 1, 29, 17, 1, 29, 18, 1, 29, 19, 1, 29, 37, 1,
                    29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29, 43, 1, 29,
                    0, 1, 30, 3, 1, 30, 4, 1, 30, 7, 1, 30, 8, 1, 30, 9, 1, 30, 11, 1,
                    30, 12, 1, 30, 13, 1, 30, 14, 1, 30, 16, 1, 30, 17, 1, 30, 18, 1, 30,
                    19, 1, 30, 37, 1, 30, 38, 1, 30, 39, 1, 30, 41, 1, 30, 42, 1, 30, 43,
                    1, 30, 0, 1, 31, 3, 1, 31, 4, 1, 31, 7, 1, 31, 8, 1, 31, 9, 1, 31,
                    11, 1, 31, 12, 1, 31, 13, 1, 31, 14, 1, 31, 16, 1, 31, 17, 1, 31, 18,
                    1, 31, 19, 1, 31, 37, 1, 31, 38, 1, 31, 39, 1, 31, 40, 1, 31, 41, 1,
                    31, 42, 1, 31, 43, 1, 31, 0, 1, 32, 3, 1, 32, 4, 1, 32, 7, 1, 32, 8,
                    1, 32, 9, 1, 32, 11, 1, 32, 12, 1, 32, 13, 1, 32, 14, 1, 32, 16, 1,
                    32, 17, 1, 32, 18, 1, 32, 19, 1, 32, 37, 1, 32, 38, 1, 32, 39, 1, 32,
                    41, 1, 32, 42, 1, 32, 43, 1, 32, 0, 1, 33, 3, 1, 33, 4, 1, 33, 7, 1,
                    33, 8, 1, 33, 9, 1, 33, 11, 1, 33, 12, 1, 33, 13, 1, 33, 14, 1, 33,
                    16, 1, 33, 17, 1, 33, 18, 1, 33, 19, 1, 33, 37, 1, 33, 38, 1, 33, 39,
                    1, 33, 40, 1, 33, 41, 1, 33, 42, 1, 33, 43, 1, 33, 0, 1, 34, 3, 1,
                    34, 4, 1, 34, 7, 1, 34, 8, 1, 34, 9, 1, 34, 11, 1, 34, 12, 1, 34, 13,
                    1, 34, 14, 1, 34, 16, 1, 34, 17, 1, 34, 18, 1, 34, 19, 1, 34, 37, 1,
                    34, 38, 1, 34, 39, 1, 34, 40, 1, 34, 41, 1, 34, 42, 1, 34, 43, 1, 34,
                    0, 1, 42, 3, 1, 42, 4, 1, 42, 7, 1, 42, 8, 1, 42, 9, 1, 42, 11, 1,
                    42, 12, 1, 42, 13, 1, 42, 14, 1, 42, 16, 1, 42, 17, 1, 42, 18, 1, 42,
                    19, 1, 42, 37, 1, 42, 42, 1, 42, 43, 1, 42, 3, 1, 112, 18, 1, 112, 0,
                    1, 111, 3, 1, 111, 7, 1, 111, 8, 1, 111, 11, 1, 111, 12, 1, 111, 13,
                    1, 111, 14, 1, 111, 17, 1, 111, 18, 1, 111, 19, 1, 111, 3, 1, 113,
                    18, 1, 113, 0, 1, 36, 3, 1, 36, 4, 1, 36, 7, 1, 36, 8, 1, 36, 9, 1,
                    36, 11, 1, 36, 12, 1, 36, 13, 1, 36, 14, 1, 36, 16, 1, 36, 17, 1, 36,
                    18, 1, 36, 19, 1, 36, 37, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1, 36, 41,
                    1, 36, 42, 1, 36, 43, 1, 36, 18, 1, 117, 18, 1, 116, 18, 1, 119, 0,
                    1, 44, 3, 1, 44, 4, 1, 44, 7, 1, 44, 8, 1, 44, 9, 1, 44, 11, 1, 44,
                    12, 1, 44, 13, 1, 44, 14, 1, 44, 16, 1, 44, 17, 1, 44, 18, 1, 44, 19,
                    1, 44, 37, 1, 44, 38, 1, 44, 39, 1, 44, 40, 1, 44, 41, 1, 44, 42, 1,
                    44, 43, 1, 44, 18, 1, 119, 0, 1, 45, 3, 1, 45, 4, 1, 45, 7, 1, 45, 8,
                    1, 45, 9, 1, 45, 11, 1, 45, 12, 1, 45, 13, 1, 45, 14, 1, 45, 16, 1,
                    45, 17, 1, 45, 18, 1, 45, 19, 1, 45, 37, 1, 45, 38, 1, 45, 39, 1, 45,
                    40, 1, 45, 41, 1, 45, 42, 1, 45, 43, 1, 45, 0, 1, 47, 3, 1, 47, 4, 1,
                    47, 7, 1, 47, 8, 1, 47, 9, 1, 47, 11, 1, 47, 12, 1, 47, 13, 1, 47,
                    14, 1, 47, 16, 1, 47, 17, 1, 47, 18, 1, 47, 19, 1, 47, 37, 1, 47, 38,
                    1, 47, 39, 1, 47, 40, 1, 47, 41, 1, 47, 42, 1, 47, 43, 1, 47, 0, 1,
                    46, 3, 1, 46, 4, 1, 46, 7, 1, 46, 8, 1, 46, 9, 1, 46, 11, 1, 46, 12,
                    1, 46, 13, 1, 46, 14, 1, 46, 16, 1, 46, 17, 1, 46, 18, 1, 46, 19, 1,
                    46, 37, 1, 46, 38, 1, 46, 39, 1, 46, 40, 1, 46, 41, 1, 46, 42, 1, 46,
                    43, 1, 46, 0, 1, 43, 3, 1, 43, 4, 1, 43, 7, 1, 43, 8, 1, 43, 9, 1,
                    43, 11, 1, 43, 12, 1, 43, 13, 1, 43, 14, 1, 43, 16, 1, 43, 17, 1, 43,
                    18, 1, 43, 19, 1, 43, 37, 1, 43, 38, 1, 43, 39, 1, 43, 40, 1, 43, 41,
                    1, 43, 42, 1, 43, 43, 1, 43, 0, 1, 14, 3, 1, 14, 4, 1, 14, 7, 1, 14,
                    8, 1, 14, 11, 1, 14, 12, 1, 14, 13, 1, 14, 14, 1, 14, 16, 1, 14, 17,
                    1, 14, 19, 1, 14, 37, 1, 14, 43, 1, 14, 0, 1, 13, 3, 1, 13, 4, 1, 13,
                    7, 1, 13, 8, 1, 13, 11, 1, 13, 12, 1, 13, 13, 1, 13, 14, 1, 13, 16,
                    1, 13, 17, 1, 13, 19, 1, 13, 37, 1, 13, 43, 1, 13, 3, 1, 99, 4, 1,
                    99, 16, 1, 99, 37, 1, 99, 43, 1, 99, 3, 1, 4, 37, 1, 4, 43, 1, 4, 0,
                    1, 12, 3, 1, 12, 4, 1, 12, 7, 1, 12, 8, 1, 12, 11, 1, 12, 12, 1, 12,
                    13, 1, 12, 14, 1, 12, 16, 1, 12, 17, 1, 12, 19, 1, 12, 37, 1, 12, 43,
                    1, 12, 3, 1, 98, 4, 1, 98, 16, 1, 98, 37, 1, 98, 43, 1, 98, 3, 1,
                    103, 16, 1, 103, 37, 1, 103, 43, 1, 103, 0, 1, 51, 3, 1, 51, 4, 1,
                    51, 11, 1, 51, 13, 1, 51, 16, 1, 51, 37, 1, 51, 43, 1, 51, 0, 1, 52,
                    3, 1, 52, 4, 1, 52, 11, 1, 52, 13, 1, 52, 16, 1, 52, 37, 1, 52, 43,
                    1, 52, 0, 1, 53, 3, 1, 53, 4, 1, 53, 11, 1, 53, 13, 1, 53, 16, 1, 53,
                    37, 1, 53, 43, 1, 53, 3, 1, 8, 4, 1, 8, 16, 1, 8, 37, 1, 8, 43, 1, 8,
                    3, 1, 7, 4, 1, 7, 16, 1, 7, 37, 1, 7, 43, 1, 7, 3, 1, 9, 4, 1, 9, 16,
                    1, 9, 37, 1, 9, 43, 1, 9, 3, 1, 10, 4, 1, 10, 16, 1, 10, 37, 1, 10,
                    43, 1, 10, 3, 1, 11, 4, 1, 11, 16, 1, 11, 37, 1, 11, 43, 1, 11, 3, 1,
                    102, 16, 1, 102, 37, 1, 102, 43, 1, 102, 3, 1, 50, 37, 1, 50, 3, 1,
                    48, 37, 1, 48, 43, 1, 48, 3, 1, 49, 37, 1, 49, 43, 1, 49, 3, 1, 6,
                    37, 1, 6, 43, 1, 6, 0, 1, 0, 4, 1, 0, 44, 1, 0, 0, 1, 1, 4, 1, 1, 44,
                    1, 1, 3, 1, 5, 37, 1, 5, 43, 1, 5, 0, 1, 71, 4, 1, 71, 44, 1, 71, 0,
                    1, 70, 4, 1, 70, 44, 1, 70, 0, 1, 73, 4, 1, 73, 44, 1, 73, 0, 1, 72,
                    4, 1, 72, 44, 1, 72, 0, 1, 62, 4, 1, 62, 44, 1, 62, 0, 1, 61, 4, 1,
                    61, 44, 1, 61, 0, 1, 63, 4, 1, 63, 44, 1, 63, 0, 1, 64, 4, 1, 64, 44,
                    1, 64, 0, 1, 65, 4, 1, 65, 44, 1, 65, 0, 1, 67, 4, 1, 67, 44, 1, 67,
                    0, 1, 66, 4, 1, 66, 44, 1, 66, 0, 1, 69, 4, 1, 69, 44, 1, 69, 0, 1,
                    68, 4, 1, 68, 44, 1, 68, 0, 1, 77, 4, 1, 77, 44, 1, 77, 0, 1, 76, 4,
                    1, 76, 44, 1, 76, 0, 1, 79, 4, 1, 79, 44, 1, 79, 0, 1, 78, 4, 1, 78,
                    44, 1, 78, 0, 1, 82, 4, 1, 82, 44, 1, 82, 0, 1, 83, 4, 1, 83, 44, 1,
                    83, 0, 1, 80, 4, 1, 80, 44, 1, 80, 0, 1, 81, 4, 1, 81, 44, 1, 81, 0,
                    1, 75, 4, 1, 75, 44, 1, 75, 0, 1, 74, 4, 1, 74, 44, 1, 74, 0, 1, 84,
                    4, 1, 84, 44, 1, 84, 0, 1, 85, 4, 1, 85, 44, 1, 85, 0, 1, 87, 4, 1,
                    87, 44, 1, 87, 0, 1, 86, 4, 1, 86, 44, 1, 86, 18, 1, 54, 18, 1, 55,
                    18, 1, 56, 18, 1, 59, 18, 1, 57, 18, 1, 58, 0, 1, 90, 4, 1, 90, 44,
                    1, 90, 18, 1, 60, 0, 1, 89, 4, 1, 89, 44, 1, 89, 0, 1, 88, 4, 1, 88,
                    44, 1, 88, 0, 1, 91, 4, 1, 91, 44, 1, 91, 0, 1, 92, 4, 1, 92, 44, 1,
                    92, 0, 1, 93, 4, 1, 93, 44, 1, 93, 44, 1, 95,
                ];
                static REDUCE_OFFSETS: &[u32] = &[
                    0, 0, 0, 3, 6, 6, 21, 78, 78, 141, 204, 204, 204, 267, 330, 393, 456,
                    462, 477, 480, 492, 492, 504, 516, 528, 528, 540, 552, 564, 564, 576,
                    588, 588, 651, 654, 654, 717, 780, 780, 780, 780, 843, 876, 936, 999,
                    1059, 1122, 1182, 1245, 1308, 1308, 1359, 1365, 1398, 1398, 1404,
                    1467, 1470, 1473, 1476, 1476, 1539, 1542, 1542, 1605, 1605, 1668,
                    1668, 1731, 1731, 1794, 1836, 1878, 1878, 1893, 1902, 1944, 1959,
                    1971, 1971, 1971, 1995, 2019, 2043, 2058, 2073, 2073, 2088, 2103,
                    2118, 2130, 2136, 2145, 2154, 2163, 2172, 2172, 2181, 2190, 2190,
                    2190, 2190, 2199, 2199, 2208, 2208, 2208, 2217, 2217, 2226, 2226,
                    2226, 2235, 2235, 2244, 2244, 2253, 2253, 2253, 2262, 2262, 2271,
                    2271, 2280, 2280, 2289, 2289, 2298, 2298, 2307, 2307, 2316, 2316,
                    2325, 2325, 2334, 2334, 2343, 2343, 2352, 2352, 2361, 2361, 2370,
                    2370, 2379, 2379, 2379, 2388, 2388, 2397, 2397, 2406, 2406, 2415,
                    2415, 2424, 2424, 2433, 2433, 2433, 2433, 2436, 2439, 2442, 2442,
                    2445, 2448, 2448, 2451, 2451, 2460, 2463, 2463, 2472, 2481, 2481,
                    2490, 2490, 2499, 2508, 2508, 2508, 2511,
                ];
                static SHIFT_TERM_FOLDS: &[u32] = &[
                    44, 16777320, 135, 16777334, 137, 16777334, 222, 16777378, 223,
                    16777378, 224, 16777378, 225, 16777378, 226, 16777378, 227, 16777378,
                    228, 16777378, 229, 16777378, 230, 16777378, 231, 16777378, 232,
                    16777378, 233, 16777378, 234, 16777378, 235, 16777378, 236, 16777378,
                    237, 16777378, 238, 16777378, 239, 16777378, 240, 16777378, 241,
                    16777378, 242, 16777378, 243, 16777378, 244, 16777378, 245, 16777378,
                    246, 16777378, 247, 16777378, 248, 16777378, 249, 16777378, 250,
                    16777378, 251, 16777378, 252, 16777378, 253, 16777378, 254, 16777378,
                    255, 16777378, 256, 16777378, 257, 16777378, 258, 16777378, 260,
                    16777378, 261, 16777378, 262, 16777378, 263, 16777378, 264, 16777378,
                    265, 33554595, 266, 33554595, 267, 33554595, 268, 33554595, 269,
                    33554595, 270, 33554595, 271, 33554595, 272, 33554595, 273, 33554595,
                    274, 33554595, 275, 33554595, 276, 33554595, 277, 33554595, 278,
                    33554595, 279, 33554595, 280, 33554595, 281, 33554595, 282, 33554595,
                    283, 33554595, 284, 33554595, 285, 33554595, 286, 33554595, 287,
                    33554595, 288, 33554595, 289, 33554595, 290, 33554595, 291, 33554595,
                    292, 33554595, 293, 33554595, 294, 33554595, 295, 33554595, 296,
                    33554595, 297, 33554595, 298, 33554595, 299, 33554595, 300, 33554595,
                    301, 33554595, 303, 33554595, 304, 33554595, 305, 33554595, 306,
                    33554595, 307, 33554595, 313, 16777378, 314, 16777378, 315, 16777378,
                    316, 16777378, 317, 16777378, 318, 16777378, 319, 16777378, 320,
                    16777378, 321, 16777378, 322, 16777378, 323, 16777378, 324, 16777378,
                    325, 16777378, 326, 16777378, 327, 16777378, 328, 16777378, 329,
                    16777378, 330, 16777378, 331, 16777378, 332, 16777378, 333, 16777378,
                    334, 16777378, 335, 16777378, 336, 16777378, 337, 16777378, 338,
                    16777378, 339, 16777378, 340, 16777378, 341, 16777378, 342, 16777378,
                    343, 16777378, 344, 16777378, 345, 16777378, 346, 16777378, 347,
                    16777378, 348, 16777378, 349, 16777378, 351, 16777378, 352, 16777378,
                    353, 16777378, 354, 16777378, 355, 16777378, 356, 33554595, 357,
                    33554595, 358, 33554595, 359, 33554595, 360, 33554595, 361, 33554595,
                    362, 33554595, 363, 33554595, 364, 33554595, 365, 33554595, 366,
                    33554595, 367, 33554595, 368, 33554595, 369, 33554595, 370, 33554595,
                    371, 33554595, 372, 33554595, 373, 33554595, 374, 33554595, 375,
                    33554595, 376, 33554595, 377, 33554595, 378, 33554595, 379, 33554595,
                    380, 33554595, 381, 33554595, 382, 33554595, 383, 33554595, 384,
                    33554595, 385, 33554595, 386, 33554595, 387, 33554595, 388, 33554595,
                    389, 33554595, 390, 33554595, 391, 33554595, 392, 33554595, 394,
                    33554595, 395, 33554595, 396, 33554595, 397, 33554595, 398, 33554595,
                    399, 16777378, 400, 16777378, 401, 16777378, 402, 16777378, 403,
                    16777378, 404, 16777378, 405, 16777378, 406, 16777378, 407, 16777378,
                    408, 16777378, 409, 16777378, 410, 16777378, 411, 16777378, 412,
                    16777378, 413, 16777378, 414, 16777378, 415, 16777378, 416, 16777378,
                    417, 16777378, 418, 16777378, 419, 16777378, 420, 16777378, 421,
                    16777378, 422, 16777378, 423, 16777378, 424, 16777378, 425, 16777378,
                    426, 16777378, 427, 16777378, 428, 16777378, 429, 16777378, 430,
                    16777378, 431, 16777378, 432, 16777378, 433, 16777378, 434, 16777378,
                    435, 16777378, 437, 16777378, 438, 16777378, 439, 16777378, 440,
                    16777378, 441, 16777378, 442, 33554595, 443, 33554595, 444, 33554595,
                    445, 33554595, 446, 33554595, 447, 33554595, 448, 33554595, 449,
                    33554595, 450, 33554595, 451, 33554595, 452, 33554595, 453, 33554595,
                    454, 33554595, 455, 33554595, 456, 33554595, 457, 33554595, 458,
                    33554595, 459, 33554595, 460, 33554595, 461, 33554595, 462, 33554595,
                    463, 33554595, 464, 33554595, 465, 33554595, 466, 33554595, 467,
                    33554595, 468, 33554595, 469, 33554595, 470, 33554595, 471, 33554595,
                    472, 33554595, 473, 33554595, 474, 33554595, 475, 33554595, 476,
                    33554595, 477, 33554595, 478, 33554595, 480, 33554595, 481, 33554595,
                    482, 33554595, 483, 33554595, 484, 33554595, 485, 16777378, 486,
                    16777378, 487, 16777378, 488, 16777378, 489, 16777378, 490, 16777378,
                    491, 16777378, 492, 16777378, 493, 16777378, 494, 16777378, 495,
                    16777378, 496, 16777378, 497, 16777378, 498, 16777378, 499, 16777378,
                    500, 16777378, 501, 16777378, 502, 16777378, 503, 16777378, 504,
                    16777378, 505, 16777378, 506, 16777378, 507, 16777378, 508, 16777378,
                    509, 16777378, 510, 16777378, 511, 16777378, 512, 16777378, 513,
                    16777378, 514, 16777378, 515, 16777378, 516, 16777378, 517, 16777378,
                    518, 16777378, 519, 16777378, 520, 16777378, 521, 16777378, 523,
                    16777378, 524, 16777378, 525, 16777378, 526, 16777378, 527, 16777378,
                    528, 33554595, 529, 33554595, 530, 33554595, 531, 33554595, 532,
                    33554595, 533, 33554595, 534, 33554595, 535, 33554595, 536, 33554595,
                    537, 33554595, 538, 33554595, 539, 33554595, 540, 33554595, 541,
                    33554595, 542, 33554595, 543, 33554595, 544, 33554595, 545, 33554595,
                    546, 33554595, 547, 33554595, 548, 33554595, 549, 33554595, 550,
                    33554595, 551, 33554595, 552, 33554595, 553, 33554595, 554, 33554595,
                    555, 33554595, 556, 33554595, 557, 33554595, 558, 33554595, 559,
                    33554595, 560, 33554595, 561, 33554595, 562, 33554595, 563, 33554595,
                    564, 33554595, 566, 33554595, 567, 33554595, 568, 33554595, 569,
                    33554595, 570, 33554595, 571, 16777378, 572, 16777378, 573, 16777378,
                    574, 16777378, 575, 16777378, 576, 16777378, 577, 16777378, 578,
                    16777378, 579, 16777378, 580, 16777378, 581, 16777378, 582, 16777378,
                    583, 16777378, 584, 16777378, 585, 16777378, 586, 16777378, 587,
                    16777378, 588, 16777378, 589, 16777378, 590, 16777378, 591, 16777378,
                    592, 16777378, 593, 16777378, 594, 16777378, 595, 16777378, 596,
                    16777378, 597, 16777378, 598, 16777378, 599, 16777378, 600, 16777378,
                    601, 16777378, 602, 16777378, 603, 16777378, 604, 16777378, 605,
                    16777378, 606, 16777378, 607, 16777378, 609, 16777378, 610, 16777378,
                    611, 16777378, 612, 16777378, 613, 16777378, 614, 33554595, 615,
                    33554595, 616, 33554595, 617, 33554595, 618, 33554595, 619, 33554595,
                    620, 33554595, 621, 33554595, 622, 33554595, 623, 33554595, 624,
                    33554595, 625, 33554595, 626, 33554595, 627, 33554595, 628, 33554595,
                    629, 33554595, 630, 33554595, 631, 33554595, 632, 33554595, 633,
                    33554595, 634, 33554595, 635, 33554595, 636, 33554595, 637, 33554595,
                    638, 33554595, 639, 33554595, 640, 33554595, 641, 33554595, 642,
                    33554595, 643, 33554595, 644, 33554595, 645, 33554595, 646, 33554595,
                    647, 33554595, 648, 33554595, 649, 33554595, 650, 33554595, 652,
                    33554595, 653, 33554595, 654, 33554595, 655, 33554595, 656, 33554595,
                    675, 16777378, 676, 16777378, 677, 16777378, 678, 16777378, 679,
                    16777378, 680, 16777378, 681, 16777378, 682, 16777378, 683, 16777378,
                    684, 16777378, 685, 16777378, 686, 16777378, 687, 16777378, 688,
                    16777378, 689, 16777378, 690, 16777378, 691, 16777378, 692, 16777378,
                    693, 16777378, 694, 16777378, 695, 16777378, 696, 16777378, 697,
                    16777378, 698, 16777378, 699, 16777378, 700, 16777378, 701, 16777378,
                    702, 16777378, 703, 16777378, 704, 16777378, 705, 16777378, 706,
                    16777378, 707, 16777378, 708, 16777378, 709, 16777378, 710, 16777378,
                    711, 16777378, 713, 16777378, 714, 16777378, 715, 16777378, 716,
                    16777378, 717, 16777378, 718, 33554595, 719, 33554595, 720, 33554595,
                    721, 33554595, 722, 33554595, 723, 33554595, 724, 33554595, 725,
                    33554595, 726, 33554595, 727, 33554595, 728, 33554595, 729, 33554595,
                    730, 33554595, 731, 33554595, 732, 33554595, 733, 33554595, 734,
                    33554595, 735, 33554595, 736, 33554595, 737, 33554595, 738, 33554595,
                    739, 33554595, 740, 33554595, 741, 33554595, 742, 33554595, 743,
                    33554595, 744, 33554595, 745, 33554595, 746, 33554595, 747, 33554595,
                    748, 33554595, 749, 33554595, 750, 33554595, 751, 33554595, 752,
                    33554595, 753, 33554595, 754, 33554595, 756, 33554595, 757, 33554595,
                    758, 33554595, 759, 33554595, 760, 33554595,
                ];
                let mut shift_term_fold_cursor = 0usize;
                static SHIFT_NONTERM_FOLDS: &[u32] = &[
                    1, 67109030, 2, 67109030, 8, 16777312, 20, 16777330, 23, 16777322,
                    26, 33554539, 36, 33620083, 41, 16777312, 46, 33554529, 49, 16777316,
                    53, 33554533, 55, 16777380, 57, 33554597, 58, 16777380, 60, 33554597,
                    61, 16777378, 63, 33554595, 64, 16777378, 66, 33554595, 67, 16777378,
                    69, 33554595, 70, 16777378, 72, 33554595, 73, 16777378, 75, 33554595,
                    76, 16777380, 78, 33554597, 79, 16777378, 81, 33554595, 85, 50331815,
                    86, 50331815,
                ];
                let mut shift_nonterm_fold_cursor = 0usize;
                let num_rules = 169usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(RULE_NAMES[i] as usize);
                    rules
                        .push(::rusty_lr_core::parser::table::RuleInfo {
                            lhs,
                            len: RULE_LENGTHS[i] as usize,
                        });
                }
                let num_states = 183usize;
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
                        let fold = if shift_term_fold_cursor < SHIFT_TERM_FOLDS.len()
                            && SHIFT_TERM_FOLDS[shift_term_fold_cursor] as usize == idx
                        {
                            let packed = SHIFT_TERM_FOLDS[shift_term_fold_cursor + 1];
                            shift_term_fold_cursor += 2;
                            ::rusty_lr_core::parser::table::FoldAction::from_packed(
                                packed,
                            )
                        } else {
                            ::rusty_lr_core::parser::table::FoldAction::None
                        };
                        shift_goto_map_term
                            .push((
                                term_class,
                                ::rusty_lr_core::parser::table::IntermediateShift::with_fold(
                                    state,
                                    push,
                                    fold,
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
                        let fold = if shift_nonterm_fold_cursor
                            < SHIFT_NONTERM_FOLDS.len()
                            && SHIFT_NONTERM_FOLDS[shift_nonterm_fold_cursor] as usize
                                == idx
                        {
                            let packed = SHIFT_NONTERM_FOLDS[shift_nonterm_fold_cursor
                                + 1];
                            shift_nonterm_fold_cursor += 2;
                            ::rusty_lr_core::parser::table::FoldAction::from_packed(
                                packed,
                            )
                        } else {
                            ::rusty_lr_core::parser::table::FoldAction::None
                        };
                        shift_goto_map_nonterm
                            .push((
                                nonterm,
                                ::rusty_lr_core::parser::table::IntermediateShift::with_fold(
                                    state,
                                    push,
                                    fold,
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
                debug_assert_eq!(shift_term_fold_cursor, SHIFT_TERM_FOLDS.len());
                debug_assert_eq!(shift_nonterm_fold_cursor, SHIFT_NONTERM_FOLDS.len());
                static CHAIN_STATE_META: &[u16] = &[10, 11, 2, 169, 170, 2, 172, 173, 2];
                static CHAIN_STEPS: &[u16] = &[32768, 17, 18, 37, 18, 37];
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
                ::rusty_lr_core::parser::table::IntermediateTables {
                    state_rows,
                    rules,
                }
                    .into()
            })
    }
    #[doc(hidden)]
    fn __rusty_lr_parser_version() -> (usize, usize, usize) {
        (4, 9, 1)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (1, 40, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (4, 9, 0)
    }
}

// ==============================Generated Codes End===============================
