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
94: Directive -> percent ident semicolon
95: Directive -> percent error semicolon
96: GrammarLine -> Rule
97: GrammarLine -> Directive
98: Grammar -> GrammarLine+
99: MappedSymbol+ -> MappedSymbol
100: MappedSymbol+ -> MappedSymbol+ MappedSymbol
101: MappedSymbol* -> MappedSymbol+
102: MappedSymbol* ->
103: PrecDef+ -> PrecDef
104: PrecDef+ -> PrecDef+ PrecDef
105: PrecDef* -> PrecDef+
106: PrecDef* ->
107: caret? -> caret
108: caret? ->
109: TerminalSetItem+ -> TerminalSetItem
110: TerminalSetItem+ -> TerminalSetItem+ TerminalSetItem
111: TerminalSetItem* -> TerminalSetItem+
112: TerminalSetItem* ->
113: Pattern+ -> Pattern
114: Pattern+ -> Pattern+ Pattern
115: Pattern* -> Pattern+
116: Pattern* ->
117: $sep(Pattern*, pipe, +) -> Pattern*
118: $sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +) pipe Pattern*
119: $sep(Pattern*, pipe, +) -> $sep(Pattern*, pipe, +)
120: comma? -> comma
121: comma? ->
122: question? -> question
123: question? ->
124: [^semicolon] -> ident
125: [^semicolon] -> colon
126: [^semicolon] -> pipe
127: [^semicolon] -> percent
128: [^semicolon] -> equal
129: [^semicolon] -> plus
130: [^semicolon] -> star
131: [^semicolon] -> question
132: [^semicolon] -> caret
133: [^semicolon] -> minus
134: [^semicolon] -> exclamation
135: [^semicolon] -> dot
136: [^semicolon] -> dollar
137: [^semicolon] -> comma
138: [^semicolon] -> int_literal
139: [^semicolon] -> byte_literal
140: [^semicolon] -> byte_str_literal
141: [^semicolon] -> char_literal
142: [^semicolon] -> str_literal
143: [^semicolon] -> [other_literal, <Others>]
144: [^semicolon] -> parengroup
145: [^semicolon] -> bracegroup
146: [^semicolon] -> lparen
147: [^semicolon] -> rparen
148: [^semicolon] -> lbracket
149: [^semicolon] -> rbracket
150: [^semicolon] -> left
151: [^semicolon] -> right
152: [^semicolon] -> token
153: [^semicolon] -> merge
154: [^semicolon] -> start
155: [^semicolon] -> tokentype
156: [^semicolon] -> userdata
157: [^semicolon] -> errortype
158: [^semicolon] -> moduleprefix
159: [^semicolon] -> lalr
160: [^semicolon] -> prec
161: [^semicolon] -> precedence
162: [^semicolon] -> optimize
163: [^semicolon] -> dprec
164: [^semicolon] -> location
165: [^semicolon] -> allow
166: [^semicolon] -> deny
167: [^semicolon]+ -> [^semicolon]
168: [^semicolon]+ -> [^semicolon]+ [^semicolon]
169: [^semicolon]+ -> [^semicolon]+
170: IdentOrLiteral+ -> IdentOrLiteral
171: IdentOrLiteral+ -> IdentOrLiteral+ IdentOrLiteral
172: IdentOrLiteral+ -> IdentOrLiteral+
173: GrammarLine+ -> GrammarLine
174: GrammarLine+ -> GrammarLine GrammarLine+
175: Augmented -> VirtualStart(0) Grammar eof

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
    ///Pattern -> Pattern plus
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
                Self::reduce_Directive_34(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            96usize => {
                Self::reduce_GrammarLine_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            99usize => {
                Self::reduce__MappedSymbolPlusInner16_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            100usize => {
                Self::reduce__MappedSymbolPlusInner16_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            102usize => {
                Self::reduce__MappedSymbolStar17_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            103usize => {
                Self::reduce__PrecDefPlusInner18_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            104usize => {
                Self::reduce__PrecDefPlusInner18_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            106usize => {
                Self::reduce__PrecDefStar19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            107usize => {
                Self::reduce__caretQuestion20_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            108usize => {
                Self::reduce__caretQuestion20_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce__TerminalSetItemPlusInner21_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce__TerminalSetItemPlusInner21_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            112usize => {
                Self::reduce__TerminalSetItemStar22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            113usize => {
                Self::reduce__PatternPlusInner23_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            114usize => {
                Self::reduce__PatternPlusInner23_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            116usize => {
                Self::reduce__PatternStar24_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            117usize => {
                Self::reduce___PatternStar24SepPlusInner25_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            118usize => {
                Self::reduce___PatternStar24SepPlusInner25_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            122usize => {
                Self::reduce__questionQuestion28_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            123usize => {
                Self::reduce__questionQuestion28_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            167usize => {
                Self::reduce___TermSet29PlusInner30_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            168usize => {
                Self::reduce___TermSet29PlusInner30_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            170usize => {
                Self::reduce__IdentOrLiteralPlusInner32_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            171usize => {
                Self::reduce__IdentOrLiteralPlusInner32_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            101usize | 105usize | 111usize | 115usize | 119usize | 169usize
            | 172usize => {
                if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            121usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            120usize | 173usize => {
                if !<Self as ::rusty_lr_core::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            174usize => {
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
            7, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 9, 9, 9,
            10, 10, 10, 11, 11, 11, 11, 11, 11, 11, 12, 12, 12, 12, 12, 12, 12, 12, 12,
            12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
            12, 12, 12, 12, 12, 12, 12, 13, 13, 14, 15, 15, 16, 16, 17, 17, 18, 18, 19,
            19, 20, 20, 21, 21, 22, 22, 23, 23, 24, 24, 25, 26, 26, 27, 27, 28, 28, 28,
            28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28,
            28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28,
            28, 28, 29, 29, 30, 31, 31, 32, 33, 33, 34,
        ],
        rule_lengths: &[
            5, 6, 1, 0, 3, 1, 3, 3, 3, 3, 3, 2, 1, 3, 3, 1, 3, 3, 1, 3, 3, 1, 3, 3, 4, 4,
            1, 1, 2, 3, 2, 3, 2, 3, 2, 1, 3, 3, 1, 1, 1, 1, 3, 8, 10, 10, 8, 9, 1, 1, 0,
            1, 1, 1, 1, 1, 1, 1, 3, 3, 1, 5, 4, 4, 5, 4, 4, 4, 4, 3, 4, 3, 4, 4, 4, 4, 4,
            4, 4, 3, 4, 3, 3, 4, 4, 4, 4, 3, 4, 4, 4, 7, 7, 4, 3, 3, 1, 1, 1, 1, 2, 1, 0,
            1, 2, 1, 0, 1, 0, 1, 2, 1, 0, 1, 2, 1, 0, 1, 3, 1, 1, 0, 1, 0, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 2, 1, 1, 2, 3,
        ],
        shift_term_data: &[
            2147516462, 2147549184, 3571716, 2147581967, 163842, 2147680256, 294919,
            327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075,
            229381, 2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413,
            2147975182, 524305, 557075, 2150006828, 2147745792, 294919, 327688,
            2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075, 2147745792,
            294919, 327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305,
            557075, 2148859948, 2148073478, 2148139008, 2148270091, 2148401165,
            2148532268, 688171, 2148204544, 2148237356, 819243, 2148335627, 2148368428,
            950315, 2148466701, 2148499500, 1081364, 2148139008, 2148270091, 2148401165,
            1245204, 1343497, 2148958247, 1540136, 1605673, 1671210, 1703979, 2147745792,
            294919, 327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305,
            557075, 1409042, 2148958247, 1540136, 1605673, 1671210, 1703979, 1507369,
            1572905, 1638441, 2147745792, 294919, 327688, 2147876875, 2147909644,
            2147942413, 2147975182, 524305, 557075, 2148958247, 1540136, 1605673,
            1671210, 2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413,
            2147975182, 524305, 557075, 2148958247, 1540136, 1605673, 1671210, 1703979,
            1900547, 2147745792, 294919, 327688, 2147876875, 2147909644, 2147942413,
            2147975182, 524305, 557075, 1998866, 2064393, 2148958247, 1540136, 1605673,
            1671210, 1703979, 2149875756, 2097191, 2228264, 2149810220, 2149613609,
            2195474, 2149613609, 2293778, 2359314, 2424850, 2490386, 2148958247, 1540136,
            1605673, 1671210, 1703979, 2621443, 3440678, 2150957100, 2147680256, 294919,
            327688, 2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075,
            2148958247, 1540136, 1605673, 1671210, 1703979, 2147680256, 294919, 327688,
            2147876875, 2147909644, 2147942413, 2147975182, 524305, 557075, 2850820,
            2883615, 3080226, 2150662188, 2150400000, 2150432779, 2150465549, 2150498348,
            2150596618, 2150629420, 2850820, 2150826000, 2150858796, 3506214, 2151088128,
            3670037, 3932182, 4096023, 4423704, 4620313, 4784154, 4915227, 5046300,
            5177373, 2152792094, 5439520, 5603361, 2153250851, 5898276, 6520869,
            2154168364, 3637286, 2150400000, 2150432779, 2150465549, 2151186476, 3735590,
            2150400000, 2150432779, 2150465549, 3899430, 2150400000, 2150432779,
            2150465549, 2151448620, 3997734, 4063270, 2151612416, 2151841836, 2151677952,
            2151677953, 2151677954, 2151677955, 2151677956, 2151677957, 2151677958,
            2151677959, 2151677960, 2151677961, 2151677962, 2151677963, 2151677964,
            2151677965, 2151677966, 2151677967, 2151677968, 2151677969, 2151677970,
            2151677971, 2151677972, 2151677973, 2151677974, 2151677975, 2151677976,
            2151677977, 2151677978, 2151677979, 2151677980, 2151677981, 2151677982,
            2151677983, 2151677984, 2151677985, 2151677986, 2151677987, 2151677988,
            2151677989, 4161574, 2151677991, 2151677992, 2151677993, 2151677994,
            2151677995, 2151743488, 2151743489, 2151743490, 2151743491, 2151743492,
            2151743493, 2151743494, 2151743495, 2151743496, 2151743497, 2151743498,
            2151743499, 2151743500, 2151743501, 2151743502, 2151743503, 2151743504,
            2151743505, 2151743506, 2151743507, 2151743508, 2151743509, 2151743510,
            2151743511, 2151743512, 2151743513, 2151743514, 2151743515, 2151743516,
            2151743517, 2151743518, 2151743519, 2151743520, 2151743521, 2151743522,
            2151743523, 2151743524, 2151743525, 2151743527, 2151743528, 2151743529,
            2151743530, 2151743531, 4325414, 4390950, 2151940096, 2152038444, 2150826000,
            2150858796, 4522022, 4587558, 2152136704, 2152202284, 4685862, 4751398,
            2151677952, 2151677953, 2151677954, 2151677955, 2151677956, 2151677957,
            2151677958, 2151677959, 2151677960, 2151677961, 2151677962, 2151677963,
            2151677964, 2151677965, 2151677966, 2151677967, 2151677968, 2151677969,
            2151677970, 2151677971, 2151677972, 2151677973, 2151677974, 2151677975,
            2151677976, 2151677977, 2151677978, 2151677979, 2151677980, 2151677981,
            2151677982, 2151677983, 2151677984, 2151677985, 2151677986, 2151677987,
            2151677988, 2151677989, 4816934, 2151677991, 2151677992, 2151677993,
            2151677994, 2151677995, 4882470, 2151677952, 2151677953, 2151677954,
            2151677955, 2151677956, 2151677957, 2151677958, 2151677959, 2151677960,
            2151677961, 2151677962, 2151677963, 2151677964, 2151677965, 2151677966,
            2151677967, 2151677968, 2151677969, 2151677970, 2151677971, 2151677972,
            2151677973, 2151677974, 2151677975, 2151677976, 2151677977, 2151677978,
            2151677979, 2151677980, 2151677981, 2151677982, 2151677983, 2151677984,
            2151677985, 2151677986, 2151677987, 2151677988, 2151677989, 4948006,
            2151677991, 2151677992, 2151677993, 2151677994, 2151677995, 5013542,
            2151677952, 2151677953, 2151677954, 2151677955, 2151677956, 2151677957,
            2151677958, 2151677959, 2151677960, 2151677961, 2151677962, 2151677963,
            2151677964, 2151677965, 2151677966, 2151677967, 2151677968, 2151677969,
            2151677970, 2151677971, 2151677972, 2151677973, 2151677974, 2151677975,
            2151677976, 2151677977, 2151677978, 2151677979, 2151677980, 2151677981,
            2151677982, 2151677983, 2151677984, 2151677985, 2151677986, 2151677987,
            2151677988, 2151677989, 5079078, 2151677991, 2151677992, 2151677993,
            2151677994, 2151677995, 5144614, 2151677952, 2151677953, 2151677954,
            2151677955, 2151677956, 2151677957, 2151677958, 2151677959, 2151677960,
            2151677961, 2151677962, 2151677963, 2151677964, 2151677965, 2151677966,
            2151677967, 2151677968, 2151677969, 2151677970, 2151677971, 2151677972,
            2151677973, 2151677974, 2151677975, 2151677976, 2151677977, 2151677978,
            2151677979, 2151677980, 2151677981, 2151677982, 2151677983, 2151677984,
            2151677985, 2151677986, 2151677987, 2151677988, 2151677989, 5210150,
            2151677991, 2151677992, 2151677993, 2151677994, 2151677995, 5275686, 5341222,
            2152857644, 5406758, 2150400000, 2150432779, 2150465549, 2152955948, 5505062,
            5570598, 2153119744, 2153185324, 5668902, 5734438, 2151677952, 2151677953,
            2151677954, 2151677955, 2151677956, 2151677957, 2151677958, 2151677959,
            2151677960, 2151677961, 2151677962, 2151677963, 2151677964, 2151677965,
            2151677966, 2151677967, 2151677968, 2151677969, 2151677970, 2151677971,
            2151677972, 2151677973, 2151677974, 2151677975, 2151677976, 2151677977,
            2151677978, 2151677979, 2151677980, 2151677981, 2151677982, 2151677983,
            2151677984, 2151677985, 2151677986, 2151677987, 2151677988, 2151677989,
            5799974, 2151677991, 2151677992, 2151677993, 2151677994, 2151677995, 5865510,
            2153414656, 2153938988, 5963793, 6422566, 2153480192, 294919, 6029320,
            2153545739, 2153644045, 557075, 2153742380, 6094891, 2153611275, 6193195,
            2153709581, 6488102, 2154037248, 2154102828, 6586406, 6651942, 6717478,
            2147549184, 3571716, 2154364973,
        ],
        shift_term_offsets: &[
            0, 1, 3, 4, 4, 5, 14, 15, 25, 25, 25, 25, 34, 34, 34, 34, 34, 44, 45, 45, 49,
            50, 52, 52, 52, 53, 55, 55, 55, 56, 58, 58, 58, 59, 59, 59, 62, 62, 63, 63,
            63, 69, 78, 79, 79, 84, 85, 85, 86, 86, 87, 87, 87, 96, 100, 109, 114, 114,
            115, 124, 124, 125, 125, 132, 135, 136, 136, 137, 137, 138, 139, 139, 140,
            140, 141, 141, 142, 142, 142, 147, 150, 159, 159, 159, 164, 173, 173, 174,
            177, 181, 181, 181, 181, 181, 181, 183, 183, 183, 183, 183, 184, 184, 186,
            186, 186, 186, 186, 187, 187, 187, 204, 205, 205, 209, 210, 210, 210, 213,
            213, 214, 214, 218, 219, 219, 220, 220, 222, 266, 266, 266, 309, 309, 310,
            310, 311, 311, 313, 315, 316, 316, 317, 317, 319, 320, 320, 321, 321, 365,
            365, 366, 366, 410, 410, 411, 411, 455, 455, 456, 456, 500, 500, 501, 501,
            503, 503, 504, 504, 508, 509, 509, 510, 510, 512, 513, 513, 514, 514, 558,
            558, 559, 559, 561, 563, 570, 570, 570, 571, 572, 572, 573, 574, 574, 574,
            574, 574, 574, 574, 574, 575, 575, 577, 578, 578, 579, 579, 580, 580, 580,
            582, 582, 583, 583,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2154233856, 6782988, 2154266637, 2154332174, 6848545, 2147614721, 2150072322,
            2151022595, 2150170629, 2148761607, 2150203400, 2150236175, 2150301712,
            2148761607, 2150039560, 2148761607, 2148794376, 2148761607, 2148925448,
            2149253142, 2149318679, 2149351448, 2149449753, 2148106259, 2148597766,
            2148630548, 2148696085, 2148663302, 2148761607, 2149515272, 2148761607,
            2149220360, 2148761607, 2149285896, 2148761607, 2148925448, 2149253142,
            2149416983, 2149941274, 2149646363, 2149744667, 2150137859, 2150170629,
            2148761607, 2150203400, 2150236175, 2150301712, 2150268933, 2148761607,
            2150203400, 2150694916, 2150727697, 2150793234, 2150531082, 2150760452,
            2150891529, 2151251978, 2151284767, 2151350304, 2151317514, 2151251978,
            2151284767, 2151514144, 2151677980, 2151710749, 2151776286, 2151743516,
            2151972873, 2151677980, 2151710749, 2152333342, 2151677980, 2151710749,
            2152464414, 2151677980, 2151710749, 2152595486, 2151677980, 2151710749,
            2152726558, 2151251978, 2151284767, 2153021472, 2151677980, 2151710749,
            2153316382, 2153807879, 2153840651, 2154233856, 6782988, 2154266637,
            2154299425,
        ],
        shift_nonterm_offsets: &[
            0, 0, 5, 6, 6, 6, 13, 13, 15, 15, 15, 15, 17, 17, 17, 17, 17, 23, 24, 24, 27,
            27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 27, 28, 28, 28, 28,
            28, 28, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 32, 32, 34, 34, 34, 34,
            38, 38, 38, 38, 39, 39, 40, 40, 40, 40, 41, 41, 41, 41, 41, 41, 41, 41, 41,
            41, 41, 41, 47, 47, 47, 47, 50, 50, 53, 53, 54, 54, 54, 54, 54, 54, 54, 54,
            54, 54, 54, 55, 55, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 59, 59, 59,
            59, 60, 60, 60, 60, 63, 63, 63, 63, 63, 63, 66, 66, 66, 67, 67, 67, 67, 67,
            67, 67, 68, 68, 68, 68, 68, 68, 68, 68, 68, 68, 71, 71, 71, 71, 74, 74, 74,
            74, 77, 77, 77, 77, 80, 80, 80, 80, 80, 80, 80, 80, 83, 83, 83, 83, 83, 83,
            83, 83, 83, 83, 86, 86, 86, 86, 86, 86, 88, 88, 88, 88, 88, 88, 88, 88, 88,
            88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 88, 92, 92, 92,
            92,
        ],
        reduce_data: &[
            2, 1, 3, 2, 1, 2, 3, 1, 102, 4, 1, 102, 16, 1, 102, 38, 1, 102, 44, 1, 102,
            0, 1, 27, 3, 1, 27, 4, 1, 27, 7, 1, 27, 8, 1, 27, 11, 1, 27, 12, 1, 27, 13,
            1, 27, 14, 1, 27, 16, 1, 27, 17, 1, 27, 19, 1, 27, 38, 1, 27, 39, 1, 27, 40,
            1, 27, 41, 1, 27, 42, 1, 27, 43, 1, 27, 44, 1, 27, 0, 1, 27, 3, 1, 27, 4, 1,
            27, 7, 1, 27, 8, 1, 27, 9, 1, 27, 11, 1, 27, 12, 1, 27, 13, 1, 27, 14, 1, 27,
            16, 1, 27, 17, 1, 27, 18, 1, 27, 19, 1, 27, 38, 1, 27, 39, 1, 27, 40, 1, 27,
            41, 1, 27, 42, 1, 27, 43, 1, 27, 44, 1, 27, 0, 1, 26, 3, 1, 26, 4, 1, 26, 7,
            1, 26, 8, 1, 26, 9, 1, 26, 11, 1, 26, 12, 1, 26, 13, 1, 26, 14, 1, 26, 16, 1,
            26, 17, 1, 26, 18, 1, 26, 19, 1, 26, 38, 1, 26, 39, 1, 26, 40, 1, 26, 41, 1,
            26, 42, 1, 26, 43, 1, 26, 44, 1, 26, 0, 1, 38, 3, 1, 38, 4, 1, 38, 7, 1, 38,
            8, 1, 38, 9, 1, 38, 11, 1, 38, 12, 1, 38, 13, 1, 38, 14, 1, 38, 16, 1, 38,
            17, 1, 38, 18, 1, 38, 19, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38,
            42, 1, 38, 43, 1, 38, 44, 1, 38, 0, 1, 39, 3, 1, 39, 4, 1, 39, 7, 1, 39, 8,
            1, 39, 9, 1, 39, 11, 1, 39, 12, 1, 39, 13, 1, 39, 14, 1, 39, 16, 1, 39, 17,
            1, 39, 18, 1, 39, 19, 1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42,
            1, 39, 43, 1, 39, 44, 1, 39, 0, 1, 40, 3, 1, 40, 4, 1, 40, 7, 1, 40, 8, 1,
            40, 9, 1, 40, 11, 1, 40, 12, 1, 40, 13, 1, 40, 14, 1, 40, 16, 1, 40, 17, 1,
            40, 18, 1, 40, 19, 1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1,
            40, 43, 1, 40, 44, 1, 40, 0, 1, 41, 3, 1, 41, 4, 1, 41, 7, 1, 41, 8, 1, 41,
            9, 1, 41, 11, 1, 41, 12, 1, 41, 13, 1, 41, 14, 1, 41, 16, 1, 41, 17, 1, 41,
            18, 1, 41, 19, 1, 41, 38, 1, 41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41,
            43, 1, 41, 44, 1, 41, 3, 1, 116, 18, 1, 116, 0, 1, 108, 11, 1, 108, 13, 1,
            108, 20, 1, 108, 44, 1, 108, 0, 1, 107, 11, 1, 107, 13, 1, 107, 20, 1, 107,
            44, 1, 107, 20, 1, 112, 0, 1, 15, 11, 1, 15, 13, 1, 15, 20, 1, 15, 0, 1, 16,
            11, 1, 16, 13, 1, 16, 20, 1, 16, 0, 1, 17, 11, 1, 17, 13, 1, 17, 20, 1, 17,
            0, 1, 21, 11, 1, 21, 13, 1, 21, 20, 1, 21, 0, 1, 22, 11, 1, 22, 13, 1, 22,
            20, 1, 22, 0, 1, 23, 11, 1, 23, 13, 1, 23, 20, 1, 23, 0, 1, 18, 11, 1, 18,
            13, 1, 18, 20, 1, 18, 0, 1, 19, 11, 1, 19, 13, 1, 19, 20, 1, 19, 0, 1, 20,
            11, 1, 20, 13, 1, 20, 20, 1, 20, 0, 1, 25, 3, 1, 25, 4, 1, 25, 7, 1, 25, 8,
            1, 25, 9, 1, 25, 11, 1, 25, 12, 1, 25, 13, 1, 25, 14, 1, 25, 16, 1, 25, 17,
            1, 25, 18, 1, 25, 19, 1, 25, 38, 1, 25, 39, 1, 25, 40, 1, 25, 41, 1, 25, 42,
            1, 25, 43, 1, 25, 44, 1, 25, 0, 1, 109, 11, 1, 109, 13, 1, 109, 20, 1, 109,
            20, 1, 111, 0, 1, 110, 11, 1, 110, 13, 1, 110, 20, 1, 110, 0, 1, 24, 3, 1,
            24, 4, 1, 24, 7, 1, 24, 8, 1, 24, 9, 1, 24, 11, 1, 24, 12, 1, 24, 13, 1, 24,
            14, 1, 24, 16, 1, 24, 17, 1, 24, 18, 1, 24, 19, 1, 24, 38, 1, 24, 39, 1, 24,
            40, 1, 24, 41, 1, 24, 42, 1, 24, 43, 1, 24, 44, 1, 24, 0, 1, 35, 3, 1, 35, 4,
            1, 35, 7, 1, 35, 8, 1, 35, 9, 1, 35, 11, 1, 35, 12, 1, 35, 13, 1, 35, 14, 1,
            35, 16, 1, 35, 17, 1, 35, 18, 1, 35, 19, 1, 35, 38, 1, 35, 39, 1, 35, 40, 1,
            35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35, 0, 1, 37, 3, 1, 37, 4, 1, 37,
            7, 1, 37, 8, 1, 37, 9, 1, 37, 11, 1, 37, 12, 1, 37, 13, 1, 37, 14, 1, 37, 16,
            1, 37, 17, 1, 37, 18, 1, 37, 19, 1, 37, 38, 1, 37, 39, 1, 37, 40, 1, 37, 41,
            1, 37, 42, 1, 37, 43, 1, 37, 44, 1, 37, 0, 1, 113, 3, 1, 113, 7, 1, 113, 8,
            1, 113, 11, 1, 113, 12, 1, 113, 13, 1, 113, 14, 1, 113, 17, 1, 113, 18, 1,
            113, 19, 1, 113, 0, 1, 28, 3, 1, 28, 4, 1, 28, 7, 1, 28, 8, 1, 28, 9, 1, 28,
            11, 1, 28, 12, 1, 28, 13, 1, 28, 14, 1, 28, 16, 1, 28, 17, 1, 28, 18, 1, 28,
            19, 1, 28, 38, 1, 28, 39, 1, 28, 40, 1, 28, 42, 1, 28, 43, 1, 28, 44, 1, 28,
            0, 1, 29, 3, 1, 29, 4, 1, 29, 7, 1, 29, 8, 1, 29, 9, 1, 29, 11, 1, 29, 12, 1,
            29, 13, 1, 29, 14, 1, 29, 16, 1, 29, 17, 1, 29, 18, 1, 29, 19, 1, 29, 38, 1,
            29, 39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29, 43, 1, 29, 44, 1, 29, 0, 1,
            30, 3, 1, 30, 4, 1, 30, 7, 1, 30, 8, 1, 30, 9, 1, 30, 11, 1, 30, 12, 1, 30,
            13, 1, 30, 14, 1, 30, 16, 1, 30, 17, 1, 30, 18, 1, 30, 19, 1, 30, 38, 1, 30,
            39, 1, 30, 40, 1, 30, 42, 1, 30, 43, 1, 30, 44, 1, 30, 0, 1, 31, 3, 1, 31, 4,
            1, 31, 7, 1, 31, 8, 1, 31, 9, 1, 31, 11, 1, 31, 12, 1, 31, 13, 1, 31, 14, 1,
            31, 16, 1, 31, 17, 1, 31, 18, 1, 31, 19, 1, 31, 38, 1, 31, 39, 1, 31, 40, 1,
            31, 41, 1, 31, 42, 1, 31, 43, 1, 31, 44, 1, 31, 0, 1, 32, 3, 1, 32, 4, 1, 32,
            7, 1, 32, 8, 1, 32, 9, 1, 32, 11, 1, 32, 12, 1, 32, 13, 1, 32, 14, 1, 32, 16,
            1, 32, 17, 1, 32, 18, 1, 32, 19, 1, 32, 38, 1, 32, 39, 1, 32, 40, 1, 32, 42,
            1, 32, 43, 1, 32, 44, 1, 32, 0, 1, 33, 3, 1, 33, 4, 1, 33, 7, 1, 33, 8, 1,
            33, 9, 1, 33, 11, 1, 33, 12, 1, 33, 13, 1, 33, 14, 1, 33, 16, 1, 33, 17, 1,
            33, 18, 1, 33, 19, 1, 33, 38, 1, 33, 39, 1, 33, 40, 1, 33, 41, 1, 33, 42, 1,
            33, 43, 1, 33, 44, 1, 33, 0, 1, 34, 3, 1, 34, 4, 1, 34, 7, 1, 34, 8, 1, 34,
            9, 1, 34, 11, 1, 34, 12, 1, 34, 13, 1, 34, 14, 1, 34, 16, 1, 34, 17, 1, 34,
            18, 1, 34, 19, 1, 34, 38, 1, 34, 39, 1, 34, 40, 1, 34, 41, 1, 34, 42, 1, 34,
            43, 1, 34, 44, 1, 34, 0, 1, 42, 3, 1, 42, 4, 1, 42, 7, 1, 42, 8, 1, 42, 9, 1,
            42, 11, 1, 42, 12, 1, 42, 13, 1, 42, 14, 1, 42, 16, 1, 42, 17, 1, 42, 18, 1,
            42, 19, 1, 42, 38, 1, 42, 43, 1, 42, 44, 1, 42, 3, 1, 115, 18, 1, 115, 0, 1,
            114, 3, 1, 114, 7, 1, 114, 8, 1, 114, 11, 1, 114, 12, 1, 114, 13, 1, 114, 14,
            1, 114, 17, 1, 114, 18, 1, 114, 19, 1, 114, 3, 1, 117, 18, 1, 117, 18, 1,
            119, 3, 1, 116, 18, 1, 116, 3, 1, 118, 18, 1, 118, 0, 1, 36, 3, 1, 36, 4, 1,
            36, 7, 1, 36, 8, 1, 36, 9, 1, 36, 11, 1, 36, 12, 1, 36, 13, 1, 36, 14, 1, 36,
            16, 1, 36, 17, 1, 36, 18, 1, 36, 19, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1, 36,
            41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 18, 1, 121, 18, 1, 120, 18, 1,
            123, 18, 1, 122, 0, 1, 44, 3, 1, 44, 4, 1, 44, 7, 1, 44, 8, 1, 44, 9, 1, 44,
            11, 1, 44, 12, 1, 44, 13, 1, 44, 14, 1, 44, 16, 1, 44, 17, 1, 44, 18, 1, 44,
            19, 1, 44, 38, 1, 44, 39, 1, 44, 40, 1, 44, 41, 1, 44, 42, 1, 44, 43, 1, 44,
            44, 1, 44, 18, 1, 123, 0, 1, 45, 3, 1, 45, 4, 1, 45, 7, 1, 45, 8, 1, 45, 9,
            1, 45, 11, 1, 45, 12, 1, 45, 13, 1, 45, 14, 1, 45, 16, 1, 45, 17, 1, 45, 18,
            1, 45, 19, 1, 45, 38, 1, 45, 39, 1, 45, 40, 1, 45, 41, 1, 45, 42, 1, 45, 43,
            1, 45, 44, 1, 45, 0, 1, 47, 3, 1, 47, 4, 1, 47, 7, 1, 47, 8, 1, 47, 9, 1, 47,
            11, 1, 47, 12, 1, 47, 13, 1, 47, 14, 1, 47, 16, 1, 47, 17, 1, 47, 18, 1, 47,
            19, 1, 47, 38, 1, 47, 39, 1, 47, 40, 1, 47, 41, 1, 47, 42, 1, 47, 43, 1, 47,
            44, 1, 47, 0, 1, 46, 3, 1, 46, 4, 1, 46, 7, 1, 46, 8, 1, 46, 9, 1, 46, 11, 1,
            46, 12, 1, 46, 13, 1, 46, 14, 1, 46, 16, 1, 46, 17, 1, 46, 18, 1, 46, 19, 1,
            46, 38, 1, 46, 39, 1, 46, 40, 1, 46, 41, 1, 46, 42, 1, 46, 43, 1, 46, 44, 1,
            46, 0, 1, 43, 3, 1, 43, 4, 1, 43, 7, 1, 43, 8, 1, 43, 9, 1, 43, 11, 1, 43,
            12, 1, 43, 13, 1, 43, 14, 1, 43, 16, 1, 43, 17, 1, 43, 18, 1, 43, 19, 1, 43,
            38, 1, 43, 39, 1, 43, 40, 1, 43, 41, 1, 43, 42, 1, 43, 43, 1, 43, 44, 1, 43,
            0, 1, 14, 3, 1, 14, 4, 1, 14, 7, 1, 14, 8, 1, 14, 11, 1, 14, 12, 1, 14, 13,
            1, 14, 14, 1, 14, 16, 1, 14, 17, 1, 14, 19, 1, 14, 38, 1, 14, 44, 1, 14, 0,
            1, 13, 3, 1, 13, 4, 1, 13, 7, 1, 13, 8, 1, 13, 11, 1, 13, 12, 1, 13, 13, 1,
            13, 14, 1, 13, 16, 1, 13, 17, 1, 13, 19, 1, 13, 38, 1, 13, 44, 1, 13, 3, 1,
            102, 4, 1, 102, 16, 1, 102, 38, 1, 102, 44, 1, 102, 3, 1, 4, 38, 1, 4, 44, 1,
            4, 0, 1, 99, 3, 1, 99, 4, 1, 99, 7, 1, 99, 8, 1, 99, 11, 1, 99, 12, 1, 99,
            13, 1, 99, 14, 1, 99, 16, 1, 99, 17, 1, 99, 19, 1, 99, 38, 1, 99, 44, 1, 99,
            0, 1, 12, 3, 1, 12, 4, 1, 12, 7, 1, 12, 8, 1, 12, 11, 1, 12, 12, 1, 12, 13,
            1, 12, 14, 1, 12, 16, 1, 12, 17, 1, 12, 19, 1, 12, 38, 1, 12, 44, 1, 12, 3,
            1, 101, 4, 1, 101, 16, 1, 101, 38, 1, 101, 44, 1, 101, 0, 1, 100, 3, 1, 100,
            4, 1, 100, 7, 1, 100, 8, 1, 100, 11, 1, 100, 12, 1, 100, 13, 1, 100, 14, 1,
            100, 16, 1, 100, 17, 1, 100, 19, 1, 100, 38, 1, 100, 44, 1, 100, 3, 1, 106,
            16, 1, 106, 38, 1, 106, 44, 1, 106, 0, 1, 51, 3, 1, 51, 4, 1, 51, 11, 1, 51,
            13, 1, 51, 16, 1, 51, 38, 1, 51, 44, 1, 51, 0, 1, 52, 3, 1, 52, 4, 1, 52, 11,
            1, 52, 13, 1, 52, 16, 1, 52, 38, 1, 52, 44, 1, 52, 0, 1, 53, 3, 1, 53, 4, 1,
            53, 11, 1, 53, 13, 1, 53, 16, 1, 53, 38, 1, 53, 44, 1, 53, 3, 1, 8, 4, 1, 8,
            16, 1, 8, 38, 1, 8, 44, 1, 8, 3, 1, 7, 4, 1, 7, 16, 1, 7, 38, 1, 7, 44, 1, 7,
            3, 1, 9, 4, 1, 9, 16, 1, 9, 38, 1, 9, 44, 1, 9, 3, 1, 10, 4, 1, 10, 16, 1,
            10, 38, 1, 10, 44, 1, 10, 3, 1, 11, 4, 1, 11, 16, 1, 11, 38, 1, 11, 44, 1,
            11, 3, 1, 103, 4, 1, 103, 16, 1, 103, 38, 1, 103, 44, 1, 103, 3, 1, 105, 16,
            1, 105, 38, 1, 105, 44, 1, 105, 3, 1, 104, 4, 1, 104, 16, 1, 104, 38, 1, 104,
            44, 1, 104, 3, 1, 50, 38, 1, 50, 3, 1, 48, 38, 1, 48, 44, 1, 48, 3, 1, 49,
            38, 1, 49, 44, 1, 49, 3, 1, 6, 38, 1, 6, 44, 1, 6, 0, 1, 0, 4, 1, 0, 45, 1,
            0, 0, 1, 1, 4, 1, 1, 45, 1, 1, 3, 1, 5, 38, 1, 5, 44, 1, 5, 0, 1, 94, 4, 1,
            94, 45, 1, 94, 0, 1, 73, 4, 1, 73, 45, 1, 73, 0, 1, 170, 11, 1, 170, 13, 1,
            170, 38, 1, 170, 38, 1, 172, 0, 1, 171, 11, 1, 171, 13, 1, 171, 38, 1, 171,
            0, 1, 72, 4, 1, 72, 45, 1, 72, 0, 1, 75, 4, 1, 75, 45, 1, 75, 0, 1, 74, 4, 1,
            74, 45, 1, 74, 0, 1, 62, 4, 1, 62, 45, 1, 62, 0, 1, 167, 1, 1, 167, 2, 1,
            167, 3, 1, 167, 4, 1, 167, 5, 1, 167, 6, 1, 167, 7, 1, 167, 8, 1, 167, 9, 1,
            167, 10, 1, 167, 11, 1, 167, 12, 1, 167, 13, 1, 167, 14, 1, 167, 15, 1, 167,
            16, 1, 167, 17, 1, 167, 18, 1, 167, 19, 1, 167, 20, 1, 167, 21, 1, 167, 22,
            1, 167, 23, 1, 167, 24, 1, 167, 25, 1, 167, 26, 1, 167, 27, 1, 167, 28, 1,
            167, 29, 1, 167, 30, 1, 167, 31, 1, 167, 32, 1, 167, 33, 1, 167, 34, 1, 167,
            35, 1, 167, 36, 1, 167, 37, 1, 167, 38, 1, 167, 39, 1, 167, 40, 1, 167, 41,
            1, 167, 42, 1, 167, 43, 1, 167, 38, 1, 169, 0, 1, 168, 1, 1, 168, 2, 1, 168,
            3, 1, 168, 4, 1, 168, 5, 1, 168, 6, 1, 168, 7, 1, 168, 8, 1, 168, 9, 1, 168,
            10, 1, 168, 11, 1, 168, 12, 1, 168, 13, 1, 168, 14, 1, 168, 15, 1, 168, 16,
            1, 168, 17, 1, 168, 18, 1, 168, 19, 1, 168, 20, 1, 168, 21, 1, 168, 22, 1,
            168, 23, 1, 168, 24, 1, 168, 25, 1, 168, 26, 1, 168, 27, 1, 168, 28, 1, 168,
            29, 1, 168, 30, 1, 168, 31, 1, 168, 32, 1, 168, 33, 1, 168, 34, 1, 168, 35,
            1, 168, 36, 1, 168, 37, 1, 168, 38, 1, 168, 39, 1, 168, 40, 1, 168, 41, 1,
            168, 42, 1, 168, 43, 1, 168, 0, 1, 61, 4, 1, 61, 45, 1, 61, 0, 1, 63, 4, 1,
            63, 45, 1, 63, 38, 1, 50, 0, 1, 64, 4, 1, 64, 45, 1, 64, 0, 1, 65, 4, 1, 65,
            45, 1, 65, 0, 1, 66, 4, 1, 66, 45, 1, 66, 0, 1, 67, 4, 1, 67, 45, 1, 67, 0,
            1, 69, 4, 1, 69, 45, 1, 69, 0, 1, 68, 4, 1, 68, 45, 1, 68, 0, 1, 71, 4, 1,
            71, 45, 1, 71, 0, 1, 70, 4, 1, 70, 45, 1, 70, 0, 1, 79, 4, 1, 79, 45, 1, 79,
            0, 1, 78, 4, 1, 78, 45, 1, 78, 0, 1, 81, 4, 1, 81, 45, 1, 81, 0, 1, 80, 4, 1,
            80, 45, 1, 80, 0, 1, 82, 4, 1, 82, 45, 1, 82, 0, 1, 83, 4, 1, 83, 45, 1, 83,
            0, 1, 77, 4, 1, 77, 45, 1, 77, 0, 1, 76, 4, 1, 76, 45, 1, 76, 0, 1, 84, 4, 1,
            84, 45, 1, 84, 0, 1, 85, 4, 1, 85, 45, 1, 85, 0, 1, 87, 4, 1, 87, 45, 1, 87,
            0, 1, 86, 4, 1, 86, 45, 1, 86, 18, 1, 54, 18, 1, 55, 18, 1, 56, 18, 1, 59,
            18, 1, 57, 18, 1, 58, 0, 1, 92, 4, 1, 92, 45, 1, 92, 18, 1, 60, 0, 1, 91, 4,
            1, 91, 45, 1, 91, 0, 1, 90, 4, 1, 90, 45, 1, 90, 0, 1, 93, 4, 1, 93, 45, 1,
            93, 0, 1, 88, 4, 1, 88, 45, 1, 88, 0, 1, 89, 4, 1, 89, 45, 1, 89, 0, 1, 95,
            4, 1, 95, 45, 1, 95, 0, 1, 96, 4, 1, 96, 45, 1, 96, 45, 1, 173, 45, 1, 174,
        ],
        reduce_offsets: &[
            0, 0, 0, 3, 6, 6, 21, 78, 78, 141, 204, 204, 204, 267, 330, 393, 456, 462,
            477, 492, 495, 507, 507, 519, 531, 543, 543, 555, 567, 579, 579, 591, 603,
            603, 666, 678, 681, 693, 693, 756, 819, 819, 819, 819, 882, 915, 975, 1038,
            1098, 1161, 1221, 1284, 1347, 1347, 1398, 1404, 1437, 1443, 1446, 1452, 1458,
            1458, 1521, 1524, 1527, 1530, 1533, 1533, 1596, 1599, 1599, 1662, 1662, 1725,
            1725, 1788, 1788, 1851, 1893, 1935, 1935, 1950, 1959, 2001, 2043, 2058, 2100,
            2112, 2112, 2112, 2136, 2160, 2184, 2199, 2214, 2214, 2229, 2244, 2259, 2274,
            2286, 2301, 2307, 2316, 2325, 2334, 2343, 2343, 2352, 2361, 2361, 2361, 2370,
            2370, 2370, 2379, 2391, 2394, 2406, 2406, 2415, 2415, 2415, 2424, 2424, 2433,
            2433, 2433, 2442, 2574, 2577, 2709, 2709, 2718, 2718, 2727, 2727, 2730, 2730,
            2739, 2739, 2748, 2748, 2748, 2757, 2757, 2766, 2766, 2775, 2775, 2784, 2784,
            2793, 2793, 2802, 2802, 2811, 2811, 2820, 2820, 2829, 2829, 2838, 2838, 2847,
            2847, 2856, 2856, 2856, 2865, 2865, 2874, 2874, 2874, 2883, 2883, 2892, 2892,
            2901, 2901, 2910, 2910, 2910, 2910, 2913, 2916, 2919, 2919, 2922, 2925, 2925,
            2928, 2928, 2937, 2940, 2940, 2949, 2958, 2958, 2967, 2967, 2967, 2976, 2976,
            2985, 2985, 2994, 3003, 3006, 3009, 3009, 3009,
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
        static ACTIONS: [u32; 9917usize] = Parser::__ROWS.actions::<9917usize>(47usize);
        static GOTOS: [u16; 7385usize] = Parser::__ROWS.gotos::<7385usize>(35usize);
        Some(::rusty_lr_core::parser::table::DirectTables {
            width: 47usize,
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
            }; 176usize];
            let mut i = 0;
            while i < 176usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 211usize];
            states[210usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[10, 11, 2, 191, 192, 2, 194, 195, 2];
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
                                let mut values = [const { None }; 6404usize];
                                values[0] = Some(
                                    TermAction::Shift(ShiftTarget::new(1, true)),
                                );
                                values[1] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, true)),
                                );
                                values[5] = Some(
                                    TermAction::Shift(ShiftTarget::new(109, false)),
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
                                values[25] = Some(TermAction::Reduce(102));
                                values[26] = Some(TermAction::Reduce(102));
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
                                values[38] = Some(TermAction::Reduce(102));
                                values[39] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[41] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[60] = Some(TermAction::Reduce(102));
                                values[66] = Some(TermAction::Reduce(102));
                                values[67] = Some(TermAction::Reduce(27));
                                values[70] = Some(TermAction::Reduce(27));
                                values[71] = Some(TermAction::Reduce(27));
                                values[72] = Some(
                                    TermAction::Shift(ShiftTarget::new(7, false)),
                                );
                                values[74] = Some(TermAction::Reduce(27));
                                values[75] = Some(TermAction::Reduce(27));
                                values[78] = Some(TermAction::Reduce(27));
                                values[79] = Some(TermAction::Reduce(27));
                                values[80] = Some(TermAction::Reduce(27));
                                values[81] = Some(TermAction::Reduce(27));
                                values[83] = Some(TermAction::Reduce(27));
                                values[84] = Some(TermAction::Reduce(27));
                                values[86] = Some(TermAction::Reduce(27));
                                values[105] = Some(TermAction::Reduce(27));
                                values[106] = Some(TermAction::Reduce(27));
                                values[107] = Some(TermAction::Reduce(27));
                                values[108] = Some(TermAction::Reduce(27));
                                values[109] = Some(TermAction::Reduce(27));
                                values[110] = Some(TermAction::Reduce(27));
                                values[111] = Some(TermAction::Reduce(27));
                                values[112] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[119] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[120] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[123] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[124] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[125] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[126] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[129] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[131] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[156] = Some(
                                    TermAction::Shift(ShiftTarget::new(77, true)),
                                );
                                values[157] = Some(TermAction::Reduce(27));
                                values[160] = Some(TermAction::Reduce(27));
                                values[161] = Some(TermAction::Reduce(27));
                                values[164] = Some(TermAction::Reduce(27));
                                values[165] = Some(TermAction::Reduce(27));
                                values[166] = Some(TermAction::Reduce(27));
                                values[168] = Some(TermAction::Reduce(27));
                                values[169] = Some(TermAction::Reduce(27));
                                values[170] = Some(TermAction::Reduce(27));
                                values[171] = Some(TermAction::Reduce(27));
                                values[173] = Some(TermAction::Reduce(27));
                                values[174] = Some(TermAction::Reduce(27));
                                values[175] = Some(TermAction::Reduce(27));
                                values[176] = Some(TermAction::Reduce(27));
                                values[195] = Some(TermAction::Reduce(27));
                                values[196] = Some(TermAction::Reduce(27));
                                values[197] = Some(TermAction::Reduce(27));
                                values[198] = Some(TermAction::Reduce(27));
                                values[199] = Some(TermAction::Reduce(27));
                                values[200] = Some(TermAction::Reduce(27));
                                values[201] = Some(TermAction::Reduce(27));
                                values[202] = Some(TermAction::Reduce(26));
                                values[205] = Some(TermAction::Reduce(26));
                                values[206] = Some(TermAction::Reduce(26));
                                values[209] = Some(TermAction::Reduce(26));
                                values[210] = Some(TermAction::Reduce(26));
                                values[211] = Some(TermAction::Reduce(26));
                                values[213] = Some(TermAction::Reduce(26));
                                values[214] = Some(TermAction::Reduce(26));
                                values[215] = Some(TermAction::Reduce(26));
                                values[216] = Some(TermAction::Reduce(26));
                                values[218] = Some(TermAction::Reduce(26));
                                values[219] = Some(TermAction::Reduce(26));
                                values[220] = Some(TermAction::Reduce(26));
                                values[221] = Some(TermAction::Reduce(26));
                                values[240] = Some(TermAction::Reduce(26));
                                values[241] = Some(TermAction::Reduce(26));
                                values[242] = Some(TermAction::Reduce(26));
                                values[243] = Some(TermAction::Reduce(26));
                                values[244] = Some(TermAction::Reduce(26));
                                values[245] = Some(TermAction::Reduce(26));
                                values[246] = Some(TermAction::Reduce(26));
                                values[247] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[254] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[255] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[258] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[259] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[260] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[261] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[264] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[266] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[267] = Some(TermAction::Reduce(38));
                                values[270] = Some(TermAction::Reduce(38));
                                values[271] = Some(TermAction::Reduce(38));
                                values[274] = Some(TermAction::Reduce(38));
                                values[275] = Some(TermAction::Reduce(38));
                                values[276] = Some(TermAction::Reduce(38));
                                values[278] = Some(TermAction::Reduce(38));
                                values[279] = Some(TermAction::Reduce(38));
                                values[280] = Some(TermAction::Reduce(38));
                                values[281] = Some(TermAction::Reduce(38));
                                values[283] = Some(TermAction::Reduce(38));
                                values[284] = Some(TermAction::Reduce(38));
                                values[285] = Some(TermAction::Reduce(38));
                                values[286] = Some(TermAction::Reduce(38));
                                values[305] = Some(TermAction::Reduce(38));
                                values[306] = Some(TermAction::Reduce(38));
                                values[307] = Some(TermAction::Reduce(38));
                                values[308] = Some(TermAction::Reduce(38));
                                values[309] = Some(TermAction::Reduce(38));
                                values[310] = Some(TermAction::Reduce(38));
                                values[311] = Some(TermAction::Reduce(38));
                                values[312] = Some(TermAction::Reduce(39));
                                values[315] = Some(TermAction::Reduce(39));
                                values[316] = Some(TermAction::Reduce(39));
                                values[319] = Some(TermAction::Reduce(39));
                                values[320] = Some(TermAction::Reduce(39));
                                values[321] = Some(TermAction::Reduce(39));
                                values[323] = Some(TermAction::Reduce(39));
                                values[324] = Some(TermAction::Reduce(39));
                                values[325] = Some(TermAction::Reduce(39));
                                values[326] = Some(TermAction::Reduce(39));
                                values[328] = Some(TermAction::Reduce(39));
                                values[329] = Some(TermAction::Reduce(39));
                                values[330] = Some(TermAction::Reduce(39));
                                values[331] = Some(TermAction::Reduce(39));
                                values[350] = Some(TermAction::Reduce(39));
                                values[351] = Some(TermAction::Reduce(39));
                                values[352] = Some(TermAction::Reduce(39));
                                values[353] = Some(TermAction::Reduce(39));
                                values[354] = Some(TermAction::Reduce(39));
                                values[355] = Some(TermAction::Reduce(39));
                                values[356] = Some(TermAction::Reduce(39));
                                values[357] = Some(TermAction::Reduce(40));
                                values[360] = Some(TermAction::Reduce(40));
                                values[361] = Some(TermAction::Reduce(40));
                                values[364] = Some(TermAction::Reduce(40));
                                values[365] = Some(TermAction::Reduce(40));
                                values[366] = Some(TermAction::Reduce(40));
                                values[368] = Some(TermAction::Reduce(40));
                                values[369] = Some(TermAction::Reduce(40));
                                values[370] = Some(TermAction::Reduce(40));
                                values[371] = Some(TermAction::Reduce(40));
                                values[373] = Some(TermAction::Reduce(40));
                                values[374] = Some(TermAction::Reduce(40));
                                values[375] = Some(TermAction::Reduce(40));
                                values[376] = Some(TermAction::Reduce(40));
                                values[395] = Some(TermAction::Reduce(40));
                                values[396] = Some(TermAction::Reduce(40));
                                values[397] = Some(TermAction::Reduce(40));
                                values[398] = Some(TermAction::Reduce(40));
                                values[399] = Some(TermAction::Reduce(40));
                                values[400] = Some(TermAction::Reduce(40));
                                values[401] = Some(TermAction::Reduce(40));
                                values[402] = Some(TermAction::Reduce(41));
                                values[405] = Some(TermAction::Reduce(41));
                                values[406] = Some(TermAction::Reduce(41));
                                values[409] = Some(TermAction::Reduce(41));
                                values[410] = Some(TermAction::Reduce(41));
                                values[411] = Some(TermAction::Reduce(41));
                                values[413] = Some(TermAction::Reduce(41));
                                values[414] = Some(TermAction::Reduce(41));
                                values[415] = Some(TermAction::Reduce(41));
                                values[416] = Some(TermAction::Reduce(41));
                                values[418] = Some(TermAction::Reduce(41));
                                values[419] = Some(TermAction::Reduce(41));
                                values[420] = Some(TermAction::Reduce(41));
                                values[421] = Some(TermAction::Reduce(41));
                                values[440] = Some(TermAction::Reduce(41));
                                values[441] = Some(TermAction::Reduce(41));
                                values[442] = Some(TermAction::Reduce(41));
                                values[443] = Some(TermAction::Reduce(41));
                                values[444] = Some(TermAction::Reduce(41));
                                values[445] = Some(TermAction::Reduce(41));
                                values[446] = Some(TermAction::Reduce(41));
                                values[447] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[450] = Some(TermAction::Reduce(116));
                                values[454] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[455] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[458] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[459] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[460] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[461] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[464] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[465] = Some(TermAction::Reduce(116));
                                values[466] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[491] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, true)),
                                );
                                values[492] = Some(TermAction::Reduce(108));
                                values[498] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, true)),
                                );
                                values[503] = Some(TermAction::Reduce(108));
                                values[505] = Some(TermAction::Reduce(108));
                                values[512] = Some(TermAction::Reduce(108));
                                values[536] = Some(TermAction::Reduce(108));
                                values[537] = Some(TermAction::Reduce(107));
                                values[548] = Some(TermAction::Reduce(107));
                                values[550] = Some(TermAction::Reduce(107));
                                values[557] = Some(TermAction::Reduce(107));
                                values[581] = Some(TermAction::Reduce(107));
                                values[582] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, true)),
                                );
                                values[593] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, true)),
                                );
                                values[595] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, true)),
                                );
                                values[602] = Some(TermAction::Reduce(112));
                                values[626] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, true)),
                                );
                                values[627] = Some(TermAction::Reduce(15));
                                values[638] = Some(TermAction::Reduce(15));
                                values[640] = Some(TermAction::Reduce(15));
                                values[647] = Some(TermAction::Reduce(15));
                                values[670] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[671] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, true)),
                                );
                                values[715] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, true)),
                                );
                                values[716] = Some(TermAction::Reduce(16));
                                values[727] = Some(TermAction::Reduce(16));
                                values[729] = Some(TermAction::Reduce(16));
                                values[736] = Some(TermAction::Reduce(16));
                                values[737] = Some(TermAction::Reduce(17));
                                values[748] = Some(TermAction::Reduce(17));
                                values[750] = Some(TermAction::Reduce(17));
                                values[757] = Some(TermAction::Reduce(17));
                                values[758] = Some(TermAction::Reduce(21));
                                values[769] = Some(TermAction::Reduce(21));
                                values[771] = Some(TermAction::Reduce(21));
                                values[778] = Some(TermAction::Reduce(21));
                                values[801] = Some(
                                    TermAction::Shift(ShiftTarget::new(25, false)),
                                );
                                values[802] = Some(
                                    TermAction::Shift(ShiftTarget::new(26, true)),
                                );
                                values[835] = Some(
                                    TermAction::Shift(ShiftTarget::new(27, true)),
                                );
                                values[836] = Some(TermAction::Reduce(22));
                                values[847] = Some(TermAction::Reduce(22));
                                values[849] = Some(TermAction::Reduce(22));
                                values[856] = Some(TermAction::Reduce(22));
                                values[857] = Some(TermAction::Reduce(23));
                                values[868] = Some(TermAction::Reduce(23));
                                values[870] = Some(TermAction::Reduce(23));
                                values[877] = Some(TermAction::Reduce(23));
                                values[878] = Some(TermAction::Reduce(18));
                                values[889] = Some(TermAction::Reduce(18));
                                values[891] = Some(TermAction::Reduce(18));
                                values[898] = Some(TermAction::Reduce(18));
                                values[921] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, false)),
                                );
                                values[922] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, true)),
                                );
                                values[953] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, true)),
                                );
                                values[954] = Some(TermAction::Reduce(19));
                                values[965] = Some(TermAction::Reduce(19));
                                values[967] = Some(TermAction::Reduce(19));
                                values[974] = Some(TermAction::Reduce(19));
                                values[975] = Some(TermAction::Reduce(20));
                                values[986] = Some(TermAction::Reduce(20));
                                values[988] = Some(TermAction::Reduce(20));
                                values[995] = Some(TermAction::Reduce(20));
                                values[996] = Some(
                                    TermAction::Shift(ShiftTarget::new(33, false)),
                                );
                                values[997] = Some(TermAction::Reduce(25));
                                values[1000] = Some(TermAction::Reduce(25));
                                values[1001] = Some(TermAction::Reduce(25));
                                values[1004] = Some(TermAction::Reduce(25));
                                values[1005] = Some(TermAction::Reduce(25));
                                values[1006] = Some(TermAction::Reduce(25));
                                values[1008] = Some(TermAction::Reduce(25));
                                values[1009] = Some(TermAction::Reduce(25));
                                values[1010] = Some(TermAction::Reduce(25));
                                values[1011] = Some(TermAction::Reduce(25));
                                values[1013] = Some(TermAction::Reduce(25));
                                values[1014] = Some(TermAction::Reduce(25));
                                values[1015] = Some(TermAction::Reduce(25));
                                values[1016] = Some(TermAction::Reduce(25));
                                values[1035] = Some(TermAction::Reduce(25));
                                values[1036] = Some(TermAction::Reduce(25));
                                values[1037] = Some(TermAction::Reduce(25));
                                values[1038] = Some(TermAction::Reduce(25));
                                values[1039] = Some(TermAction::Reduce(25));
                                values[1040] = Some(TermAction::Reduce(25));
                                values[1041] = Some(TermAction::Reduce(25));
                                values[1042] = Some(TermAction::Reduce(109));
                                values[1053] = Some(TermAction::Reduce(109));
                                values[1055] = Some(TermAction::Reduce(109));
                                values[1062] = Some(TermAction::Reduce(109));
                                values[1063] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, true)),
                                );
                                values[1074] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, true)),
                                );
                                values[1076] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, true)),
                                );
                                values[1083] = Some(TermAction::Reduce(111));
                                values[1084] = Some(TermAction::Reduce(110));
                                values[1095] = Some(TermAction::Reduce(110));
                                values[1097] = Some(TermAction::Reduce(110));
                                values[1104] = Some(TermAction::Reduce(110));
                                values[1105] = Some(
                                    TermAction::Shift(ShiftTarget::new(38, false)),
                                );
                                values[1106] = Some(TermAction::Reduce(24));
                                values[1109] = Some(TermAction::Reduce(24));
                                values[1110] = Some(TermAction::Reduce(24));
                                values[1113] = Some(TermAction::Reduce(24));
                                values[1114] = Some(TermAction::Reduce(24));
                                values[1115] = Some(TermAction::Reduce(24));
                                values[1117] = Some(TermAction::Reduce(24));
                                values[1118] = Some(TermAction::Reduce(24));
                                values[1119] = Some(TermAction::Reduce(24));
                                values[1120] = Some(TermAction::Reduce(24));
                                values[1122] = Some(TermAction::Reduce(24));
                                values[1123] = Some(TermAction::Reduce(24));
                                values[1124] = Some(TermAction::Reduce(24));
                                values[1125] = Some(TermAction::Reduce(24));
                                values[1144] = Some(TermAction::Reduce(24));
                                values[1145] = Some(TermAction::Reduce(24));
                                values[1146] = Some(TermAction::Reduce(24));
                                values[1147] = Some(TermAction::Reduce(24));
                                values[1148] = Some(TermAction::Reduce(24));
                                values[1149] = Some(TermAction::Reduce(24));
                                values[1150] = Some(TermAction::Reduce(24));
                                values[1151] = Some(TermAction::Reduce(35));
                                values[1154] = Some(TermAction::Reduce(35));
                                values[1155] = Some(TermAction::Reduce(35));
                                values[1158] = Some(TermAction::Reduce(35));
                                values[1159] = Some(TermAction::Reduce(35));
                                values[1160] = Some(TermAction::Reduce(35));
                                values[1162] = Some(TermAction::Reduce(35));
                                values[1163] = Some(TermAction::Reduce(35));
                                values[1164] = Some(TermAction::Reduce(35));
                                values[1165] = Some(TermAction::Reduce(35));
                                values[1167] = Some(TermAction::Reduce(35));
                                values[1168] = Some(TermAction::Reduce(35));
                                values[1169] = Some(TermAction::Reduce(35));
                                values[1170] = Some(TermAction::Reduce(35));
                                values[1189] = Some(TermAction::Reduce(35));
                                values[1190] = Some(TermAction::Reduce(35));
                                values[1191] = Some(TermAction::Reduce(35));
                                values[1192] = Some(TermAction::Reduce(35));
                                values[1193] = Some(TermAction::Reduce(35));
                                values[1194] = Some(TermAction::Reduce(35));
                                values[1195] = Some(TermAction::Reduce(35));
                                values[1196] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[1226] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[1227] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1228] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1229] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1230] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1231] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[1238] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[1239] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1242] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[1243] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1244] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1245] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1248] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[1250] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1251] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
                                values[1252] = Some(TermAction::Reduce(37));
                                values[1255] = Some(TermAction::Reduce(37));
                                values[1256] = Some(TermAction::Reduce(37));
                                values[1259] = Some(TermAction::Reduce(37));
                                values[1260] = Some(TermAction::Reduce(37));
                                values[1261] = Some(TermAction::Reduce(37));
                                values[1263] = Some(TermAction::Reduce(37));
                                values[1264] = Some(TermAction::Reduce(37));
                                values[1265] = Some(TermAction::Reduce(37));
                                values[1266] = Some(TermAction::Reduce(37));
                                values[1268] = Some(TermAction::Reduce(37));
                                values[1269] = Some(TermAction::Reduce(37));
                                values[1270] = Some(TermAction::Reduce(37));
                                values[1271] = Some(TermAction::Reduce(37));
                                values[1290] = Some(TermAction::Reduce(37));
                                values[1291] = Some(TermAction::Reduce(37));
                                values[1292] = Some(TermAction::Reduce(37));
                                values[1293] = Some(TermAction::Reduce(37));
                                values[1294] = Some(TermAction::Reduce(37));
                                values[1295] = Some(TermAction::Reduce(37));
                                values[1296] = Some(TermAction::Reduce(37));
                                values[1297] = Some(TermAction::Reduce(113));
                                values[1300] = Some(TermAction::Reduce(113));
                                values[1304] = Some(TermAction::Reduce(113));
                                values[1305] = Some(TermAction::Reduce(113));
                                values[1308] = Some(TermAction::Reduce(113));
                                values[1309] = Some(TermAction::Reduce(113));
                                values[1310] = Some(TermAction::Reduce(113));
                                values[1311] = Some(TermAction::Reduce(113));
                                values[1314] = Some(TermAction::Reduce(113));
                                values[1315] = Some(TermAction::Reduce(113));
                                values[1316] = Some(TermAction::Reduce(113));
                                values[1336] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[1337] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1338] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1339] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1340] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1341] = Some(TermAction::Reduce(28));
                                values[1344] = Some(TermAction::Reduce(28));
                                values[1345] = Some(TermAction::Reduce(28));
                                values[1348] = Some(TermAction::Reduce(28));
                                values[1349] = Some(TermAction::Reduce(28));
                                values[1350] = Some(TermAction::Reduce(28));
                                values[1352] = Some(TermAction::Reduce(28));
                                values[1353] = Some(TermAction::Reduce(28));
                                values[1354] = Some(TermAction::Reduce(28));
                                values[1355] = Some(TermAction::Reduce(28));
                                values[1357] = Some(TermAction::Reduce(28));
                                values[1358] = Some(TermAction::Reduce(28));
                                values[1359] = Some(TermAction::Reduce(28));
                                values[1360] = Some(TermAction::Reduce(28));
                                values[1379] = Some(TermAction::Reduce(28));
                                values[1380] = Some(TermAction::Reduce(28));
                                values[1381] = Some(TermAction::Reduce(28));
                                values[1382] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1383] = Some(TermAction::Reduce(28));
                                values[1384] = Some(TermAction::Reduce(28));
                                values[1385] = Some(TermAction::Reduce(28));
                                values[1386] = Some(TermAction::Reduce(29));
                                values[1389] = Some(TermAction::Reduce(29));
                                values[1390] = Some(TermAction::Reduce(29));
                                values[1393] = Some(TermAction::Reduce(29));
                                values[1394] = Some(TermAction::Reduce(29));
                                values[1395] = Some(TermAction::Reduce(29));
                                values[1397] = Some(TermAction::Reduce(29));
                                values[1398] = Some(TermAction::Reduce(29));
                                values[1399] = Some(TermAction::Reduce(29));
                                values[1400] = Some(TermAction::Reduce(29));
                                values[1402] = Some(TermAction::Reduce(29));
                                values[1403] = Some(TermAction::Reduce(29));
                                values[1404] = Some(TermAction::Reduce(29));
                                values[1405] = Some(TermAction::Reduce(29));
                                values[1424] = Some(TermAction::Reduce(29));
                                values[1425] = Some(TermAction::Reduce(29));
                                values[1426] = Some(TermAction::Reduce(29));
                                values[1427] = Some(TermAction::Reduce(29));
                                values[1428] = Some(TermAction::Reduce(29));
                                values[1429] = Some(TermAction::Reduce(29));
                                values[1430] = Some(TermAction::Reduce(29));
                                values[1431] = Some(TermAction::Reduce(30));
                                values[1434] = Some(TermAction::Reduce(30));
                                values[1435] = Some(TermAction::Reduce(30));
                                values[1438] = Some(TermAction::Reduce(30));
                                values[1439] = Some(TermAction::Reduce(30));
                                values[1440] = Some(TermAction::Reduce(30));
                                values[1442] = Some(TermAction::Reduce(30));
                                values[1443] = Some(TermAction::Reduce(30));
                                values[1444] = Some(TermAction::Reduce(30));
                                values[1445] = Some(TermAction::Reduce(30));
                                values[1447] = Some(TermAction::Reduce(30));
                                values[1448] = Some(TermAction::Reduce(30));
                                values[1449] = Some(TermAction::Reduce(30));
                                values[1450] = Some(TermAction::Reduce(30));
                                values[1469] = Some(TermAction::Reduce(30));
                                values[1470] = Some(TermAction::Reduce(30));
                                values[1471] = Some(TermAction::Reduce(30));
                                values[1472] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1473] = Some(TermAction::Reduce(30));
                                values[1474] = Some(TermAction::Reduce(30));
                                values[1475] = Some(TermAction::Reduce(30));
                                values[1476] = Some(TermAction::Reduce(31));
                                values[1479] = Some(TermAction::Reduce(31));
                                values[1480] = Some(TermAction::Reduce(31));
                                values[1483] = Some(TermAction::Reduce(31));
                                values[1484] = Some(TermAction::Reduce(31));
                                values[1485] = Some(TermAction::Reduce(31));
                                values[1487] = Some(TermAction::Reduce(31));
                                values[1488] = Some(TermAction::Reduce(31));
                                values[1489] = Some(TermAction::Reduce(31));
                                values[1490] = Some(TermAction::Reduce(31));
                                values[1492] = Some(TermAction::Reduce(31));
                                values[1493] = Some(TermAction::Reduce(31));
                                values[1494] = Some(TermAction::Reduce(31));
                                values[1495] = Some(TermAction::Reduce(31));
                                values[1514] = Some(TermAction::Reduce(31));
                                values[1515] = Some(TermAction::Reduce(31));
                                values[1516] = Some(TermAction::Reduce(31));
                                values[1517] = Some(TermAction::Reduce(31));
                                values[1518] = Some(TermAction::Reduce(31));
                                values[1519] = Some(TermAction::Reduce(31));
                                values[1520] = Some(TermAction::Reduce(31));
                                values[1521] = Some(TermAction::Reduce(32));
                                values[1524] = Some(TermAction::Reduce(32));
                                values[1525] = Some(TermAction::Reduce(32));
                                values[1528] = Some(TermAction::Reduce(32));
                                values[1529] = Some(TermAction::Reduce(32));
                                values[1530] = Some(TermAction::Reduce(32));
                                values[1532] = Some(TermAction::Reduce(32));
                                values[1533] = Some(TermAction::Reduce(32));
                                values[1534] = Some(TermAction::Reduce(32));
                                values[1535] = Some(TermAction::Reduce(32));
                                values[1537] = Some(TermAction::Reduce(32));
                                values[1538] = Some(TermAction::Reduce(32));
                                values[1539] = Some(TermAction::Reduce(32));
                                values[1540] = Some(TermAction::Reduce(32));
                                values[1559] = Some(TermAction::Reduce(32));
                                values[1560] = Some(TermAction::Reduce(32));
                                values[1561] = Some(TermAction::Reduce(32));
                                values[1562] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1563] = Some(TermAction::Reduce(32));
                                values[1564] = Some(TermAction::Reduce(32));
                                values[1565] = Some(TermAction::Reduce(32));
                                values[1566] = Some(TermAction::Reduce(33));
                                values[1569] = Some(TermAction::Reduce(33));
                                values[1570] = Some(TermAction::Reduce(33));
                                values[1573] = Some(TermAction::Reduce(33));
                                values[1574] = Some(TermAction::Reduce(33));
                                values[1575] = Some(TermAction::Reduce(33));
                                values[1577] = Some(TermAction::Reduce(33));
                                values[1578] = Some(TermAction::Reduce(33));
                                values[1579] = Some(TermAction::Reduce(33));
                                values[1580] = Some(TermAction::Reduce(33));
                                values[1582] = Some(TermAction::Reduce(33));
                                values[1583] = Some(TermAction::Reduce(33));
                                values[1584] = Some(TermAction::Reduce(33));
                                values[1585] = Some(TermAction::Reduce(33));
                                values[1604] = Some(TermAction::Reduce(33));
                                values[1605] = Some(TermAction::Reduce(33));
                                values[1606] = Some(TermAction::Reduce(33));
                                values[1607] = Some(TermAction::Reduce(33));
                                values[1608] = Some(TermAction::Reduce(33));
                                values[1609] = Some(TermAction::Reduce(33));
                                values[1610] = Some(TermAction::Reduce(33));
                                values[1611] = Some(TermAction::Reduce(34));
                                values[1614] = Some(TermAction::Reduce(34));
                                values[1615] = Some(TermAction::Reduce(34));
                                values[1618] = Some(TermAction::Reduce(34));
                                values[1619] = Some(TermAction::Reduce(34));
                                values[1620] = Some(TermAction::Reduce(34));
                                values[1622] = Some(TermAction::Reduce(34));
                                values[1623] = Some(TermAction::Reduce(34));
                                values[1624] = Some(TermAction::Reduce(34));
                                values[1625] = Some(TermAction::Reduce(34));
                                values[1627] = Some(TermAction::Reduce(34));
                                values[1628] = Some(TermAction::Reduce(34));
                                values[1629] = Some(TermAction::Reduce(34));
                                values[1630] = Some(TermAction::Reduce(34));
                                values[1649] = Some(TermAction::Reduce(34));
                                values[1650] = Some(TermAction::Reduce(34));
                                values[1651] = Some(TermAction::Reduce(34));
                                values[1652] = Some(TermAction::Reduce(34));
                                values[1653] = Some(TermAction::Reduce(34));
                                values[1654] = Some(TermAction::Reduce(34));
                                values[1655] = Some(TermAction::Reduce(34));
                                values[1656] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[1663] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[1664] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1667] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[1668] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1669] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1670] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1673] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[1675] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1676] = Some(TermAction::Reduce(42));
                                values[1679] = Some(TermAction::Reduce(42));
                                values[1680] = Some(TermAction::Reduce(42));
                                values[1683] = Some(TermAction::Reduce(42));
                                values[1684] = Some(TermAction::Reduce(42));
                                values[1685] = Some(TermAction::Reduce(42));
                                values[1687] = Some(TermAction::Reduce(42));
                                values[1688] = Some(TermAction::Reduce(42));
                                values[1689] = Some(TermAction::Reduce(42));
                                values[1690] = Some(TermAction::Reduce(42));
                                values[1692] = Some(TermAction::Reduce(42));
                                values[1693] = Some(TermAction::Reduce(42));
                                values[1694] = Some(TermAction::Reduce(42));
                                values[1695] = Some(TermAction::Reduce(42));
                                values[1714] = Some(TermAction::Reduce(42));
                                values[1715] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[1716] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1717] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1718] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1719] = Some(TermAction::Reduce(42));
                                values[1720] = Some(TermAction::Reduce(42));
                                values[1721] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[1724] = Some(TermAction::Reduce(115));
                                values[1728] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[1729] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1732] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[1733] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1734] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1735] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1738] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[1739] = Some(TermAction::Reduce(115));
                                values[1740] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1741] = Some(TermAction::Reduce(114));
                                values[1744] = Some(TermAction::Reduce(114));
                                values[1748] = Some(TermAction::Reduce(114));
                                values[1749] = Some(TermAction::Reduce(114));
                                values[1752] = Some(TermAction::Reduce(114));
                                values[1753] = Some(TermAction::Reduce(114));
                                values[1754] = Some(TermAction::Reduce(114));
                                values[1755] = Some(TermAction::Reduce(114));
                                values[1758] = Some(TermAction::Reduce(114));
                                values[1759] = Some(TermAction::Reduce(114));
                                values[1760] = Some(TermAction::Reduce(114));
                                values[1780] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[1781] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1782] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1783] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1784] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1785] = Some(TermAction::Reduce(117));
                                values[1800] = Some(TermAction::Reduce(117));
                                values[1801] = Some(
                                    TermAction::Shift(ShiftTarget::new(58, false)),
                                );
                                values[1816] = Some(TermAction::Reduce(119));
                                values[1817] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, true)),
                                );
                                values[1820] = Some(TermAction::Reduce(116));
                                values[1824] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[1825] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[1828] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[1829] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[1830] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[1831] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[1834] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[1835] = Some(TermAction::Reduce(116));
                                values[1836] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[1837] = Some(TermAction::Reduce(118));
                                values[1852] = Some(TermAction::Reduce(118));
                                values[1853] = Some(
                                    TermAction::Shift(ShiftTarget::new(61, false)),
                                );
                                values[1854] = Some(TermAction::Reduce(36));
                                values[1857] = Some(TermAction::Reduce(36));
                                values[1858] = Some(TermAction::Reduce(36));
                                values[1861] = Some(TermAction::Reduce(36));
                                values[1862] = Some(TermAction::Reduce(36));
                                values[1863] = Some(TermAction::Reduce(36));
                                values[1865] = Some(TermAction::Reduce(36));
                                values[1866] = Some(TermAction::Reduce(36));
                                values[1867] = Some(TermAction::Reduce(36));
                                values[1868] = Some(TermAction::Reduce(36));
                                values[1870] = Some(TermAction::Reduce(36));
                                values[1871] = Some(TermAction::Reduce(36));
                                values[1872] = Some(TermAction::Reduce(36));
                                values[1873] = Some(TermAction::Reduce(36));
                                values[1892] = Some(TermAction::Reduce(36));
                                values[1893] = Some(TermAction::Reduce(36));
                                values[1894] = Some(TermAction::Reduce(36));
                                values[1895] = Some(TermAction::Reduce(36));
                                values[1896] = Some(TermAction::Reduce(36));
                                values[1897] = Some(TermAction::Reduce(36));
                                values[1898] = Some(TermAction::Reduce(36));
                                values[1899] = Some(
                                    TermAction::Shift(ShiftTarget::new(63, false)),
                                );
                                values[1908] = Some(TermAction::Reduce(121));
                                values[1929] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[1930] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1931] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1932] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1933] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1934] = Some(
                                    TermAction::Shift(ShiftTarget::new(73, true)),
                                );
                                values[1935] = Some(TermAction::Reduce(120));
                                values[1956] = Some(
                                    TermAction::Shift(ShiftTarget::new(64, false)),
                                );
                                values[1957] = Some(
                                    TermAction::Shift(ShiftTarget::new(68, false)),
                                );
                                values[1961] = Some(
                                    TermAction::Shift(ShiftTarget::new(71, true)),
                                );
                                values[1962] = Some(TermAction::Reduce(123));
                                values[1985] = Some(
                                    TermAction::Shift(ShiftTarget::new(65, true)),
                                );
                                values[1986] = Some(TermAction::Reduce(122));
                                values[1987] = Some(
                                    TermAction::Shift(ShiftTarget::new(67, false)),
                                );
                                values[1988] = Some(TermAction::Reduce(44));
                                values[1991] = Some(TermAction::Reduce(44));
                                values[1992] = Some(TermAction::Reduce(44));
                                values[1995] = Some(TermAction::Reduce(44));
                                values[1996] = Some(TermAction::Reduce(44));
                                values[1997] = Some(TermAction::Reduce(44));
                                values[1999] = Some(TermAction::Reduce(44));
                                values[2000] = Some(TermAction::Reduce(44));
                                values[2001] = Some(TermAction::Reduce(44));
                                values[2002] = Some(TermAction::Reduce(44));
                                values[2004] = Some(TermAction::Reduce(44));
                                values[2005] = Some(TermAction::Reduce(44));
                                values[2006] = Some(TermAction::Reduce(44));
                                values[2007] = Some(TermAction::Reduce(44));
                                values[2026] = Some(TermAction::Reduce(44));
                                values[2027] = Some(TermAction::Reduce(44));
                                values[2028] = Some(TermAction::Reduce(44));
                                values[2029] = Some(TermAction::Reduce(44));
                                values[2030] = Some(TermAction::Reduce(44));
                                values[2031] = Some(TermAction::Reduce(44));
                                values[2032] = Some(TermAction::Reduce(44));
                                values[2033] = Some(TermAction::Reduce(123));
                                values[2056] = Some(
                                    TermAction::Shift(ShiftTarget::new(65, true)),
                                );
                                values[2057] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[2058] = Some(TermAction::Reduce(45));
                                values[2061] = Some(TermAction::Reduce(45));
                                values[2062] = Some(TermAction::Reduce(45));
                                values[2065] = Some(TermAction::Reduce(45));
                                values[2066] = Some(TermAction::Reduce(45));
                                values[2067] = Some(TermAction::Reduce(45));
                                values[2069] = Some(TermAction::Reduce(45));
                                values[2070] = Some(TermAction::Reduce(45));
                                values[2071] = Some(TermAction::Reduce(45));
                                values[2072] = Some(TermAction::Reduce(45));
                                values[2074] = Some(TermAction::Reduce(45));
                                values[2075] = Some(TermAction::Reduce(45));
                                values[2076] = Some(TermAction::Reduce(45));
                                values[2077] = Some(TermAction::Reduce(45));
                                values[2096] = Some(TermAction::Reduce(45));
                                values[2097] = Some(TermAction::Reduce(45));
                                values[2098] = Some(TermAction::Reduce(45));
                                values[2099] = Some(TermAction::Reduce(45));
                                values[2100] = Some(TermAction::Reduce(45));
                                values[2101] = Some(TermAction::Reduce(45));
                                values[2102] = Some(TermAction::Reduce(45));
                                values[2103] = Some(
                                    TermAction::Shift(ShiftTarget::new(72, false)),
                                );
                                values[2104] = Some(TermAction::Reduce(47));
                                values[2107] = Some(TermAction::Reduce(47));
                                values[2108] = Some(TermAction::Reduce(47));
                                values[2111] = Some(TermAction::Reduce(47));
                                values[2112] = Some(TermAction::Reduce(47));
                                values[2113] = Some(TermAction::Reduce(47));
                                values[2115] = Some(TermAction::Reduce(47));
                                values[2116] = Some(TermAction::Reduce(47));
                                values[2117] = Some(TermAction::Reduce(47));
                                values[2118] = Some(TermAction::Reduce(47));
                                values[2120] = Some(TermAction::Reduce(47));
                                values[2121] = Some(TermAction::Reduce(47));
                                values[2122] = Some(TermAction::Reduce(47));
                                values[2123] = Some(TermAction::Reduce(47));
                                values[2142] = Some(TermAction::Reduce(47));
                                values[2143] = Some(TermAction::Reduce(47));
                                values[2144] = Some(TermAction::Reduce(47));
                                values[2145] = Some(TermAction::Reduce(47));
                                values[2146] = Some(TermAction::Reduce(47));
                                values[2147] = Some(TermAction::Reduce(47));
                                values[2148] = Some(TermAction::Reduce(47));
                                values[2149] = Some(
                                    TermAction::Shift(ShiftTarget::new(74, false)),
                                );
                                values[2150] = Some(TermAction::Reduce(46));
                                values[2153] = Some(TermAction::Reduce(46));
                                values[2154] = Some(TermAction::Reduce(46));
                                values[2157] = Some(TermAction::Reduce(46));
                                values[2158] = Some(TermAction::Reduce(46));
                                values[2159] = Some(TermAction::Reduce(46));
                                values[2161] = Some(TermAction::Reduce(46));
                                values[2162] = Some(TermAction::Reduce(46));
                                values[2163] = Some(TermAction::Reduce(46));
                                values[2164] = Some(TermAction::Reduce(46));
                                values[2166] = Some(TermAction::Reduce(46));
                                values[2167] = Some(TermAction::Reduce(46));
                                values[2168] = Some(TermAction::Reduce(46));
                                values[2169] = Some(TermAction::Reduce(46));
                                values[2188] = Some(TermAction::Reduce(46));
                                values[2189] = Some(TermAction::Reduce(46));
                                values[2190] = Some(TermAction::Reduce(46));
                                values[2191] = Some(TermAction::Reduce(46));
                                values[2192] = Some(TermAction::Reduce(46));
                                values[2193] = Some(TermAction::Reduce(46));
                                values[2194] = Some(TermAction::Reduce(46));
                                values[2195] = Some(
                                    TermAction::Shift(ShiftTarget::new(76, false)),
                                );
                                values[2196] = Some(TermAction::Reduce(43));
                                values[2199] = Some(TermAction::Reduce(43));
                                values[2200] = Some(TermAction::Reduce(43));
                                values[2203] = Some(TermAction::Reduce(43));
                                values[2204] = Some(TermAction::Reduce(43));
                                values[2205] = Some(TermAction::Reduce(43));
                                values[2207] = Some(TermAction::Reduce(43));
                                values[2208] = Some(TermAction::Reduce(43));
                                values[2209] = Some(TermAction::Reduce(43));
                                values[2210] = Some(TermAction::Reduce(43));
                                values[2212] = Some(TermAction::Reduce(43));
                                values[2213] = Some(TermAction::Reduce(43));
                                values[2214] = Some(TermAction::Reduce(43));
                                values[2215] = Some(TermAction::Reduce(43));
                                values[2234] = Some(TermAction::Reduce(43));
                                values[2235] = Some(TermAction::Reduce(43));
                                values[2236] = Some(TermAction::Reduce(43));
                                values[2237] = Some(TermAction::Reduce(43));
                                values[2238] = Some(TermAction::Reduce(43));
                                values[2239] = Some(TermAction::Reduce(43));
                                values[2240] = Some(TermAction::Reduce(43));
                                values[2241] = Some(TermAction::Reduce(14));
                                values[2244] = Some(TermAction::Reduce(14));
                                values[2245] = Some(TermAction::Reduce(14));
                                values[2248] = Some(TermAction::Reduce(14));
                                values[2249] = Some(TermAction::Reduce(14));
                                values[2252] = Some(TermAction::Reduce(14));
                                values[2253] = Some(TermAction::Reduce(14));
                                values[2254] = Some(TermAction::Reduce(14));
                                values[2255] = Some(TermAction::Reduce(14));
                                values[2257] = Some(TermAction::Reduce(14));
                                values[2258] = Some(TermAction::Reduce(14));
                                values[2260] = Some(TermAction::Reduce(14));
                                values[2279] = Some(TermAction::Reduce(14));
                                values[2285] = Some(TermAction::Reduce(14));
                                values[2286] = Some(TermAction::Reduce(13));
                                values[2289] = Some(TermAction::Reduce(13));
                                values[2290] = Some(TermAction::Reduce(13));
                                values[2293] = Some(TermAction::Reduce(13));
                                values[2294] = Some(TermAction::Reduce(13));
                                values[2297] = Some(TermAction::Reduce(13));
                                values[2298] = Some(TermAction::Reduce(13));
                                values[2299] = Some(TermAction::Reduce(13));
                                values[2300] = Some(TermAction::Reduce(13));
                                values[2302] = Some(TermAction::Reduce(13));
                                values[2303] = Some(TermAction::Reduce(13));
                                values[2305] = Some(TermAction::Reduce(13));
                                values[2324] = Some(TermAction::Reduce(13));
                                values[2325] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[2326] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[2327] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[2328] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[2329] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[2330] = Some(TermAction::Reduce(13));
                                values[2331] = Some(
                                    TermAction::Shift(ShiftTarget::new(80, false)),
                                );
                                values[2366] = Some(
                                    TermAction::Shift(ShiftTarget::new(105, false)),
                                );
                                values[2372] = Some(
                                    TermAction::Shift(ShiftTarget::new(106, true)),
                                );
                                values[2373] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, true)),
                                );
                                values[2376] = Some(TermAction::Reduce(102));
                                values[2377] = Some(TermAction::Reduce(102));
                                values[2380] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2381] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[2384] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[2385] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[2386] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[2387] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[2389] = Some(TermAction::Reduce(102));
                                values[2390] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[2392] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[2411] = Some(TermAction::Reduce(102));
                                values[2417] = Some(TermAction::Reduce(102));
                                values[2418] = Some(TermAction::Reduce(4));
                                values[2453] = Some(TermAction::Reduce(4));
                                values[2459] = Some(TermAction::Reduce(4));
                                values[2460] = Some(TermAction::Reduce(99));
                                values[2463] = Some(TermAction::Reduce(99));
                                values[2464] = Some(TermAction::Reduce(99));
                                values[2467] = Some(TermAction::Reduce(99));
                                values[2468] = Some(TermAction::Reduce(99));
                                values[2471] = Some(TermAction::Reduce(99));
                                values[2472] = Some(TermAction::Reduce(99));
                                values[2473] = Some(TermAction::Reduce(99));
                                values[2474] = Some(TermAction::Reduce(99));
                                values[2476] = Some(TermAction::Reduce(99));
                                values[2477] = Some(TermAction::Reduce(99));
                                values[2479] = Some(TermAction::Reduce(99));
                                values[2498] = Some(TermAction::Reduce(99));
                                values[2504] = Some(TermAction::Reduce(99));
                                values[2505] = Some(TermAction::Reduce(12));
                                values[2508] = Some(TermAction::Reduce(12));
                                values[2509] = Some(TermAction::Reduce(12));
                                values[2512] = Some(TermAction::Reduce(12));
                                values[2513] = Some(TermAction::Reduce(12));
                                values[2516] = Some(TermAction::Reduce(12));
                                values[2517] = Some(TermAction::Reduce(12));
                                values[2518] = Some(TermAction::Reduce(12));
                                values[2519] = Some(TermAction::Reduce(12));
                                values[2521] = Some(TermAction::Reduce(12));
                                values[2522] = Some(TermAction::Reduce(12));
                                values[2524] = Some(TermAction::Reduce(12));
                                values[2543] = Some(TermAction::Reduce(12));
                                values[2544] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, true)),
                                );
                                values[2545] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[2546] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[2547] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[2548] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[2549] = Some(TermAction::Reduce(12));
                                values[2550] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, true)),
                                );
                                values[2553] = Some(TermAction::Reduce(101));
                                values[2554] = Some(TermAction::Reduce(101));
                                values[2557] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2558] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[2561] = Some(
                                    TermAction::Shift(ShiftTarget::new(12, true)),
                                );
                                values[2562] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, true)),
                                );
                                values[2563] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, true)),
                                );
                                values[2564] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, true)),
                                );
                                values[2566] = Some(TermAction::Reduce(101));
                                values[2567] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[2569] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[2588] = Some(TermAction::Reduce(101));
                                values[2594] = Some(TermAction::Reduce(101));
                                values[2595] = Some(TermAction::Reduce(100));
                                values[2598] = Some(TermAction::Reduce(100));
                                values[2599] = Some(TermAction::Reduce(100));
                                values[2602] = Some(TermAction::Reduce(100));
                                values[2603] = Some(TermAction::Reduce(100));
                                values[2606] = Some(TermAction::Reduce(100));
                                values[2607] = Some(TermAction::Reduce(100));
                                values[2608] = Some(TermAction::Reduce(100));
                                values[2609] = Some(TermAction::Reduce(100));
                                values[2611] = Some(TermAction::Reduce(100));
                                values[2612] = Some(TermAction::Reduce(100));
                                values[2614] = Some(TermAction::Reduce(100));
                                values[2633] = Some(TermAction::Reduce(100));
                                values[2639] = Some(TermAction::Reduce(100));
                                values[2640] = Some(TermAction::Reduce(106));
                                values[2641] = Some(
                                    TermAction::Shift(ShiftTarget::new(87, false)),
                                );
                                values[2653] = Some(TermAction::Reduce(106));
                                values[2675] = Some(TermAction::Reduce(106));
                                values[2681] = Some(TermAction::Reduce(106));
                                values[2682] = Some(
                                    TermAction::Shift(ShiftTarget::new(88, false)),
                                );
                                values[2685] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, false)),
                                );
                                values[2695] = Some(
                                    TermAction::Shift(ShiftTarget::new(97, true)),
                                );
                                values[2696] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, true)),
                                );
                                values[2707] = Some(
                                    TermAction::Shift(ShiftTarget::new(90, true)),
                                );
                                values[2709] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, true)),
                                );
                                values[2740] = Some(
                                    TermAction::Shift(ShiftTarget::new(92, true)),
                                );
                                values[2741] = Some(TermAction::Reduce(51));
                                values[2744] = Some(TermAction::Reduce(51));
                                values[2745] = Some(TermAction::Reduce(51));
                                values[2752] = Some(TermAction::Reduce(51));
                                values[2754] = Some(TermAction::Reduce(51));
                                values[2757] = Some(TermAction::Reduce(51));
                                values[2779] = Some(TermAction::Reduce(51));
                                values[2785] = Some(TermAction::Reduce(51));
                                values[2786] = Some(TermAction::Reduce(52));
                                values[2789] = Some(TermAction::Reduce(52));
                                values[2790] = Some(TermAction::Reduce(52));
                                values[2797] = Some(TermAction::Reduce(52));
                                values[2799] = Some(TermAction::Reduce(52));
                                values[2802] = Some(TermAction::Reduce(52));
                                values[2824] = Some(TermAction::Reduce(52));
                                values[2830] = Some(TermAction::Reduce(52));
                                values[2831] = Some(TermAction::Reduce(53));
                                values[2834] = Some(TermAction::Reduce(53));
                                values[2835] = Some(TermAction::Reduce(53));
                                values[2842] = Some(TermAction::Reduce(53));
                                values[2844] = Some(TermAction::Reduce(53));
                                values[2847] = Some(TermAction::Reduce(53));
                                values[2869] = Some(TermAction::Reduce(53));
                                values[2875] = Some(TermAction::Reduce(53));
                                values[2876] = Some(TermAction::Reduce(8));
                                values[2877] = Some(TermAction::Reduce(8));
                                values[2889] = Some(TermAction::Reduce(8));
                                values[2911] = Some(TermAction::Reduce(8));
                                values[2917] = Some(TermAction::Reduce(8));
                                values[2918] = Some(TermAction::Reduce(7));
                                values[2919] = Some(TermAction::Reduce(7));
                                values[2931] = Some(TermAction::Reduce(7));
                                values[2953] = Some(TermAction::Reduce(7));
                                values[2959] = Some(TermAction::Reduce(7));
                                values[2960] = Some(
                                    TermAction::Shift(ShiftTarget::new(95, true)),
                                );
                                values[2994] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, true)),
                                );
                                values[2995] = Some(TermAction::Reduce(9));
                                values[2996] = Some(TermAction::Reduce(9));
                                values[3008] = Some(TermAction::Reduce(9));
                                values[3030] = Some(TermAction::Reduce(9));
                                values[3036] = Some(TermAction::Reduce(9));
                                values[3037] = Some(TermAction::Reduce(10));
                                values[3038] = Some(TermAction::Reduce(10));
                                values[3050] = Some(TermAction::Reduce(10));
                                values[3072] = Some(TermAction::Reduce(10));
                                values[3078] = Some(TermAction::Reduce(10));
                                values[3079] = Some(TermAction::Reduce(11));
                                values[3080] = Some(TermAction::Reduce(11));
                                values[3092] = Some(TermAction::Reduce(11));
                                values[3114] = Some(TermAction::Reduce(11));
                                values[3120] = Some(TermAction::Reduce(11));
                                values[3121] = Some(TermAction::Reduce(103));
                                values[3122] = Some(TermAction::Reduce(103));
                                values[3134] = Some(TermAction::Reduce(103));
                                values[3156] = Some(TermAction::Reduce(103));
                                values[3162] = Some(TermAction::Reduce(103));
                                values[3163] = Some(TermAction::Reduce(105));
                                values[3164] = Some(
                                    TermAction::Shift(ShiftTarget::new(87, false)),
                                );
                                values[3176] = Some(TermAction::Reduce(105));
                                values[3198] = Some(TermAction::Reduce(105));
                                values[3204] = Some(TermAction::Reduce(105));
                                values[3205] = Some(TermAction::Reduce(104));
                                values[3206] = Some(TermAction::Reduce(104));
                                values[3218] = Some(TermAction::Reduce(104));
                                values[3240] = Some(TermAction::Reduce(104));
                                values[3246] = Some(TermAction::Reduce(104));
                                values[3247] = Some(TermAction::Reduce(50));
                                values[3260] = Some(
                                    TermAction::Shift(ShiftTarget::new(102, true)),
                                );
                                values[3282] = Some(TermAction::Reduce(50));
                                values[3288] = Some(
                                    TermAction::Shift(ShiftTarget::new(103, true)),
                                );
                                values[3289] = Some(TermAction::Reduce(48));
                                values[3324] = Some(TermAction::Reduce(48));
                                values[3330] = Some(TermAction::Reduce(48));
                                values[3331] = Some(TermAction::Reduce(49));
                                values[3366] = Some(TermAction::Reduce(49));
                                values[3372] = Some(TermAction::Reduce(49));
                                values[3373] = Some(TermAction::Reduce(6));
                                values[3408] = Some(TermAction::Reduce(6));
                                values[3414] = Some(TermAction::Reduce(6));
                                values[3415] = Some(TermAction::Reduce(0));
                                values[3419] = Some(TermAction::Reduce(0));
                                values[3460] = Some(TermAction::Reduce(0));
                                values[3461] = Some(
                                    TermAction::Shift(ShiftTarget::new(107, false)),
                                );
                                values[3462] = Some(TermAction::Reduce(1));
                                values[3466] = Some(TermAction::Reduce(1));
                                values[3507] = Some(TermAction::Reduce(1));
                                values[3508] = Some(TermAction::Reduce(5));
                                values[3543] = Some(TermAction::Reduce(5));
                                values[3549] = Some(TermAction::Reduce(5));
                                values[3550] = Some(
                                    TermAction::Shift(ShiftTarget::new(110, true)),
                                );
                                values[3571] = Some(
                                    TermAction::Shift(ShiftTarget::new(112, false)),
                                );
                                values[3572] = Some(
                                    TermAction::Shift(ShiftTarget::new(120, false)),
                                );
                                values[3573] = Some(
                                    TermAction::Shift(ShiftTarget::new(125, false)),
                                );
                                values[3574] = Some(
                                    TermAction::Shift(ShiftTarget::new(135, false)),
                                );
                                values[3575] = Some(
                                    TermAction::Shift(ShiftTarget::new(141, false)),
                                );
                                values[3576] = Some(
                                    TermAction::Shift(ShiftTarget::new(146, false)),
                                );
                                values[3577] = Some(
                                    TermAction::Shift(ShiftTarget::new(150, false)),
                                );
                                values[3578] = Some(
                                    TermAction::Shift(ShiftTarget::new(154, false)),
                                );
                                values[3579] = Some(
                                    TermAction::Shift(ShiftTarget::new(158, false)),
                                );
                                values[3580] = Some(
                                    TermAction::Shift(ShiftTarget::new(162, true)),
                                );
                                values[3582] = Some(
                                    TermAction::Shift(ShiftTarget::new(166, false)),
                                );
                                values[3583] = Some(
                                    TermAction::Shift(ShiftTarget::new(171, false)),
                                );
                                values[3585] = Some(
                                    TermAction::Shift(ShiftTarget::new(176, true)),
                                );
                                values[3586] = Some(
                                    TermAction::Shift(ShiftTarget::new(180, false)),
                                );
                                values[3587] = Some(
                                    TermAction::Shift(ShiftTarget::new(199, false)),
                                );
                                values[3594] = Some(
                                    TermAction::Shift(ShiftTarget::new(204, true)),
                                );
                                values[3595] = Some(
                                    TermAction::Shift(ShiftTarget::new(111, false)),
                                );
                                values[3596] = Some(TermAction::Reduce(94));
                                values[3600] = Some(TermAction::Reduce(94));
                                values[3641] = Some(TermAction::Reduce(94));
                                values[3642] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, true)),
                                );
                                values[3653] = Some(
                                    TermAction::Shift(ShiftTarget::new(90, true)),
                                );
                                values[3655] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, true)),
                                );
                                values[3686] = Some(
                                    TermAction::Shift(ShiftTarget::new(113, true)),
                                );
                                values[3687] = Some(
                                    TermAction::Shift(ShiftTarget::new(114, false)),
                                );
                                values[3688] = Some(TermAction::Reduce(73));
                                values[3692] = Some(TermAction::Reduce(73));
                                values[3733] = Some(TermAction::Reduce(73));
                                values[3734] = Some(TermAction::Reduce(170));
                                values[3745] = Some(TermAction::Reduce(170));
                                values[3747] = Some(TermAction::Reduce(170));
                                values[3772] = Some(TermAction::Reduce(170));
                                values[3773] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, true)),
                                );
                                values[3784] = Some(
                                    TermAction::Shift(ShiftTarget::new(90, true)),
                                );
                                values[3786] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, true)),
                                );
                                values[3811] = Some(TermAction::Reduce(172));
                                values[3812] = Some(TermAction::Reduce(171));
                                values[3823] = Some(TermAction::Reduce(171));
                                values[3825] = Some(TermAction::Reduce(171));
                                values[3850] = Some(TermAction::Reduce(171));
                                values[3851] = Some(
                                    TermAction::Shift(ShiftTarget::new(119, false)),
                                );
                                values[3852] = Some(TermAction::Reduce(72));
                                values[3856] = Some(TermAction::Reduce(72));
                                values[3897] = Some(TermAction::Reduce(72));
                                values[3898] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, true)),
                                );
                                values[3909] = Some(
                                    TermAction::Shift(ShiftTarget::new(90, true)),
                                );
                                values[3911] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, true)),
                                );
                                values[3942] = Some(
                                    TermAction::Shift(ShiftTarget::new(121, true)),
                                );
                                values[3943] = Some(
                                    TermAction::Shift(ShiftTarget::new(122, false)),
                                );
                                values[3944] = Some(TermAction::Reduce(75));
                                values[3948] = Some(TermAction::Reduce(75));
                                values[3989] = Some(TermAction::Reduce(75));
                                values[3990] = Some(
                                    TermAction::Shift(ShiftTarget::new(124, false)),
                                );
                                values[3991] = Some(TermAction::Reduce(74));
                                values[3995] = Some(TermAction::Reduce(74));
                                values[4036] = Some(TermAction::Reduce(74));
                                values[4037] = Some(
                                    TermAction::Shift(ShiftTarget::new(126, true)),
                                );
                                values[4081] = Some(
                                    TermAction::Shift(ShiftTarget::new(133, true)),
                                );
                                values[4082] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4083] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4084] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4085] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4086] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4087] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4088] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4089] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4090] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4091] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4092] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4093] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4094] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4095] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4096] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4097] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4098] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4099] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4100] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4101] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4102] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4103] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4104] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4105] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4106] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4107] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4108] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4109] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4110] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4111] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4112] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4113] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4114] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4115] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4116] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4117] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4118] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4119] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4120] = Some(
                                    TermAction::Shift(ShiftTarget::new(127, false)),
                                );
                                values[4121] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4122] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4123] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4124] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4125] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4126] = Some(TermAction::Reduce(62));
                                values[4130] = Some(TermAction::Reduce(62));
                                values[4171] = Some(TermAction::Reduce(62));
                                values[4172] = Some(TermAction::Reduce(167));
                                values[4173] = Some(TermAction::Reduce(167));
                                values[4174] = Some(TermAction::Reduce(167));
                                values[4175] = Some(TermAction::Reduce(167));
                                values[4176] = Some(TermAction::Reduce(167));
                                values[4177] = Some(TermAction::Reduce(167));
                                values[4178] = Some(TermAction::Reduce(167));
                                values[4179] = Some(TermAction::Reduce(167));
                                values[4180] = Some(TermAction::Reduce(167));
                                values[4181] = Some(TermAction::Reduce(167));
                                values[4182] = Some(TermAction::Reduce(167));
                                values[4183] = Some(TermAction::Reduce(167));
                                values[4184] = Some(TermAction::Reduce(167));
                                values[4185] = Some(TermAction::Reduce(167));
                                values[4186] = Some(TermAction::Reduce(167));
                                values[4187] = Some(TermAction::Reduce(167));
                                values[4188] = Some(TermAction::Reduce(167));
                                values[4189] = Some(TermAction::Reduce(167));
                                values[4190] = Some(TermAction::Reduce(167));
                                values[4191] = Some(TermAction::Reduce(167));
                                values[4192] = Some(TermAction::Reduce(167));
                                values[4193] = Some(TermAction::Reduce(167));
                                values[4194] = Some(TermAction::Reduce(167));
                                values[4195] = Some(TermAction::Reduce(167));
                                values[4196] = Some(TermAction::Reduce(167));
                                values[4197] = Some(TermAction::Reduce(167));
                                values[4198] = Some(TermAction::Reduce(167));
                                values[4199] = Some(TermAction::Reduce(167));
                                values[4200] = Some(TermAction::Reduce(167));
                                values[4201] = Some(TermAction::Reduce(167));
                                values[4202] = Some(TermAction::Reduce(167));
                                values[4203] = Some(TermAction::Reduce(167));
                                values[4204] = Some(TermAction::Reduce(167));
                                values[4205] = Some(TermAction::Reduce(167));
                                values[4206] = Some(TermAction::Reduce(167));
                                values[4207] = Some(TermAction::Reduce(167));
                                values[4208] = Some(TermAction::Reduce(167));
                                values[4209] = Some(TermAction::Reduce(167));
                                values[4210] = Some(TermAction::Reduce(167));
                                values[4211] = Some(TermAction::Reduce(167));
                                values[4212] = Some(TermAction::Reduce(167));
                                values[4213] = Some(TermAction::Reduce(167));
                                values[4214] = Some(TermAction::Reduce(167));
                                values[4215] = Some(TermAction::Reduce(167));
                                values[4216] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4217] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4218] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4219] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4220] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4221] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4222] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4223] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4224] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4225] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4226] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4227] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4228] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4229] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4230] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4231] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4232] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4233] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4234] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4235] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4236] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4237] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4238] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4239] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4240] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4241] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4242] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4243] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4244] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4245] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4246] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4247] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4248] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4249] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4250] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4251] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4252] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4253] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
                                );
                                values[4254] = Some(TermAction::Reduce(169));
                                values[4255] = Some(
                                    TermAction::Shift(ShiftTarget::new(130, true)),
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
                                values[4260] = Some(TermAction::Reduce(168));
                                values[4261] = Some(TermAction::Reduce(168));
                                values[4262] = Some(TermAction::Reduce(168));
                                values[4263] = Some(TermAction::Reduce(168));
                                values[4264] = Some(TermAction::Reduce(168));
                                values[4265] = Some(TermAction::Reduce(168));
                                values[4266] = Some(TermAction::Reduce(168));
                                values[4267] = Some(TermAction::Reduce(168));
                                values[4268] = Some(TermAction::Reduce(168));
                                values[4269] = Some(TermAction::Reduce(168));
                                values[4270] = Some(TermAction::Reduce(168));
                                values[4271] = Some(TermAction::Reduce(168));
                                values[4272] = Some(TermAction::Reduce(168));
                                values[4273] = Some(TermAction::Reduce(168));
                                values[4274] = Some(TermAction::Reduce(168));
                                values[4275] = Some(TermAction::Reduce(168));
                                values[4276] = Some(TermAction::Reduce(168));
                                values[4277] = Some(TermAction::Reduce(168));
                                values[4278] = Some(TermAction::Reduce(168));
                                values[4279] = Some(TermAction::Reduce(168));
                                values[4280] = Some(TermAction::Reduce(168));
                                values[4281] = Some(TermAction::Reduce(168));
                                values[4282] = Some(TermAction::Reduce(168));
                                values[4283] = Some(TermAction::Reduce(168));
                                values[4284] = Some(TermAction::Reduce(168));
                                values[4285] = Some(TermAction::Reduce(168));
                                values[4286] = Some(TermAction::Reduce(168));
                                values[4287] = Some(TermAction::Reduce(168));
                                values[4288] = Some(TermAction::Reduce(168));
                                values[4289] = Some(TermAction::Reduce(168));
                                values[4290] = Some(TermAction::Reduce(168));
                                values[4291] = Some(TermAction::Reduce(168));
                                values[4292] = Some(TermAction::Reduce(168));
                                values[4293] = Some(TermAction::Reduce(168));
                                values[4294] = Some(TermAction::Reduce(168));
                                values[4295] = Some(TermAction::Reduce(168));
                                values[4296] = Some(TermAction::Reduce(168));
                                values[4297] = Some(TermAction::Reduce(168));
                                values[4298] = Some(TermAction::Reduce(168));
                                values[4299] = Some(TermAction::Reduce(168));
                                values[4300] = Some(TermAction::Reduce(168));
                                values[4301] = Some(TermAction::Reduce(168));
                                values[4302] = Some(TermAction::Reduce(168));
                                values[4303] = Some(TermAction::Reduce(168));
                                values[4304] = Some(
                                    TermAction::Shift(ShiftTarget::new(132, false)),
                                );
                                values[4305] = Some(TermAction::Reduce(61));
                                values[4309] = Some(TermAction::Reduce(61));
                                values[4350] = Some(TermAction::Reduce(61));
                                values[4351] = Some(
                                    TermAction::Shift(ShiftTarget::new(134, false)),
                                );
                                values[4352] = Some(TermAction::Reduce(63));
                                values[4356] = Some(TermAction::Reduce(63));
                                values[4397] = Some(TermAction::Reduce(63));
                                values[4398] = Some(
                                    TermAction::Shift(ShiftTarget::new(136, true)),
                                );
                                values[4442] = Some(
                                    TermAction::Shift(ShiftTarget::new(139, true)),
                                );
                                values[4443] = Some(
                                    TermAction::Shift(ShiftTarget::new(102, true)),
                                );
                                values[4465] = Some(TermAction::Reduce(50));
                                values[4471] = Some(
                                    TermAction::Shift(ShiftTarget::new(103, true)),
                                );
                                values[4472] = Some(
                                    TermAction::Shift(ShiftTarget::new(138, false)),
                                );
                                values[4473] = Some(TermAction::Reduce(64));
                                values[4477] = Some(TermAction::Reduce(64));
                                values[4518] = Some(TermAction::Reduce(64));
                                values[4519] = Some(
                                    TermAction::Shift(ShiftTarget::new(140, false)),
                                );
                                values[4520] = Some(TermAction::Reduce(65));
                                values[4524] = Some(TermAction::Reduce(65));
                                values[4565] = Some(TermAction::Reduce(65));
                                values[4566] = Some(
                                    TermAction::Shift(ShiftTarget::new(142, true)),
                                );
                                values[4610] = Some(
                                    TermAction::Shift(ShiftTarget::new(144, true)),
                                );
                                values[4611] = Some(
                                    TermAction::Shift(ShiftTarget::new(143, false)),
                                );
                                values[4612] = Some(TermAction::Reduce(66));
                                values[4616] = Some(TermAction::Reduce(66));
                                values[4657] = Some(TermAction::Reduce(66));
                                values[4658] = Some(
                                    TermAction::Shift(ShiftTarget::new(145, false)),
                                );
                                values[4659] = Some(TermAction::Reduce(67));
                                values[4663] = Some(TermAction::Reduce(67));
                                values[4704] = Some(TermAction::Reduce(67));
                                values[4705] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4706] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4707] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4708] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4709] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4710] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4711] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4712] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4713] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4714] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4715] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4716] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4717] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4718] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4719] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4720] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4721] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4722] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4723] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4724] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4725] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4726] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4727] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4728] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4729] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4730] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4731] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4732] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4733] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4734] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4735] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4736] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4737] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4738] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4739] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4740] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4741] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4742] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4743] = Some(
                                    TermAction::Shift(ShiftTarget::new(147, false)),
                                );
                                values[4744] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4745] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4746] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4747] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4748] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4749] = Some(TermAction::Reduce(69));
                                values[4753] = Some(TermAction::Reduce(69));
                                values[4794] = Some(TermAction::Reduce(69));
                                values[4795] = Some(
                                    TermAction::Shift(ShiftTarget::new(149, false)),
                                );
                                values[4796] = Some(TermAction::Reduce(68));
                                values[4800] = Some(TermAction::Reduce(68));
                                values[4841] = Some(TermAction::Reduce(68));
                                values[4842] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4843] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4844] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4845] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4846] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4847] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4848] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4849] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4850] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4851] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4852] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4853] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4854] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4855] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4856] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4857] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4858] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4859] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4860] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4861] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4862] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4863] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4864] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4865] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4866] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4867] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4868] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4869] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4870] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4871] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4872] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4873] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4874] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4875] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4876] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4877] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4878] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4879] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4880] = Some(
                                    TermAction::Shift(ShiftTarget::new(151, false)),
                                );
                                values[4881] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4882] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4883] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4884] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4885] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4886] = Some(TermAction::Reduce(71));
                                values[4890] = Some(TermAction::Reduce(71));
                                values[4931] = Some(TermAction::Reduce(71));
                                values[4932] = Some(
                                    TermAction::Shift(ShiftTarget::new(153, false)),
                                );
                                values[4933] = Some(TermAction::Reduce(70));
                                values[4937] = Some(TermAction::Reduce(70));
                                values[4978] = Some(TermAction::Reduce(70));
                                values[4979] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4980] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4981] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4982] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4983] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4984] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4985] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4986] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4987] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4988] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4989] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4990] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4991] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4992] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4993] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4994] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4995] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4996] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4997] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4998] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[4999] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5000] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5001] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5002] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5003] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5004] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5005] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5006] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5007] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5008] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5009] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5010] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5011] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5012] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5013] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5014] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5015] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5016] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5017] = Some(
                                    TermAction::Shift(ShiftTarget::new(155, false)),
                                );
                                values[5018] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5019] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5020] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5021] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5022] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5023] = Some(TermAction::Reduce(79));
                                values[5027] = Some(TermAction::Reduce(79));
                                values[5068] = Some(TermAction::Reduce(79));
                                values[5069] = Some(
                                    TermAction::Shift(ShiftTarget::new(157, false)),
                                );
                                values[5070] = Some(TermAction::Reduce(78));
                                values[5074] = Some(TermAction::Reduce(78));
                                values[5115] = Some(TermAction::Reduce(78));
                                values[5116] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5117] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5118] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5119] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5120] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5121] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5122] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5123] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5124] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5125] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5126] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5127] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5128] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5129] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5130] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5131] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5132] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5133] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5134] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5135] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5136] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5137] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5138] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5139] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5140] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5141] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5142] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5143] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5144] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5145] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5146] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5147] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5148] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5149] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5150] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5151] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5152] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5153] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5154] = Some(
                                    TermAction::Shift(ShiftTarget::new(159, false)),
                                );
                                values[5155] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5156] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5157] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5158] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5159] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5160] = Some(TermAction::Reduce(81));
                                values[5164] = Some(TermAction::Reduce(81));
                                values[5205] = Some(TermAction::Reduce(81));
                                values[5206] = Some(
                                    TermAction::Shift(ShiftTarget::new(161, false)),
                                );
                                values[5207] = Some(TermAction::Reduce(80));
                                values[5211] = Some(TermAction::Reduce(80));
                                values[5252] = Some(TermAction::Reduce(80));
                                values[5253] = Some(
                                    TermAction::Shift(ShiftTarget::new(163, false)),
                                );
                                values[5259] = Some(
                                    TermAction::Shift(ShiftTarget::new(164, true)),
                                );
                                values[5260] = Some(TermAction::Reduce(82));
                                values[5264] = Some(TermAction::Reduce(82));
                                values[5305] = Some(TermAction::Reduce(82));
                                values[5306] = Some(
                                    TermAction::Shift(ShiftTarget::new(165, false)),
                                );
                                values[5307] = Some(TermAction::Reduce(83));
                                values[5311] = Some(TermAction::Reduce(83));
                                values[5352] = Some(TermAction::Reduce(83));
                                values[5353] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, true)),
                                );
                                values[5364] = Some(
                                    TermAction::Shift(ShiftTarget::new(90, true)),
                                );
                                values[5366] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, true)),
                                );
                                values[5397] = Some(
                                    TermAction::Shift(ShiftTarget::new(167, true)),
                                );
                                values[5398] = Some(
                                    TermAction::Shift(ShiftTarget::new(168, false)),
                                );
                                values[5399] = Some(TermAction::Reduce(77));
                                values[5403] = Some(TermAction::Reduce(77));
                                values[5444] = Some(TermAction::Reduce(77));
                                values[5445] = Some(
                                    TermAction::Shift(ShiftTarget::new(170, false)),
                                );
                                values[5446] = Some(TermAction::Reduce(76));
                                values[5450] = Some(TermAction::Reduce(76));
                                values[5491] = Some(TermAction::Reduce(76));
                                values[5492] = Some(
                                    TermAction::Shift(ShiftTarget::new(172, true)),
                                );
                                values[5536] = Some(
                                    TermAction::Shift(ShiftTarget::new(174, true)),
                                );
                                values[5537] = Some(
                                    TermAction::Shift(ShiftTarget::new(173, false)),
                                );
                                values[5538] = Some(TermAction::Reduce(84));
                                values[5542] = Some(TermAction::Reduce(84));
                                values[5583] = Some(TermAction::Reduce(84));
                                values[5584] = Some(
                                    TermAction::Shift(ShiftTarget::new(175, false)),
                                );
                                values[5585] = Some(TermAction::Reduce(85));
                                values[5589] = Some(TermAction::Reduce(85));
                                values[5630] = Some(TermAction::Reduce(85));
                                values[5631] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5632] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5633] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5634] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5635] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5636] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5637] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5638] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5639] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5640] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5641] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5642] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5643] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5644] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5645] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5646] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5647] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5648] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5649] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5650] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5651] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5652] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5653] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5654] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5655] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5656] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5657] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5658] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5659] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5660] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5661] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5662] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5663] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5664] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5665] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5666] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5667] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5668] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5669] = Some(
                                    TermAction::Shift(ShiftTarget::new(177, false)),
                                );
                                values[5670] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5671] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5672] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5673] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5674] = Some(
                                    TermAction::Shift(ShiftTarget::new(128, true)),
                                );
                                values[5675] = Some(TermAction::Reduce(87));
                                values[5679] = Some(TermAction::Reduce(87));
                                values[5720] = Some(TermAction::Reduce(87));
                                values[5721] = Some(
                                    TermAction::Shift(ShiftTarget::new(179, false)),
                                );
                                values[5722] = Some(TermAction::Reduce(86));
                                values[5726] = Some(TermAction::Reduce(86));
                                values[5767] = Some(TermAction::Reduce(86));
                                values[5768] = Some(
                                    TermAction::Shift(ShiftTarget::new(181, true)),
                                );
                                values[5812] = Some(
                                    TermAction::Shift(ShiftTarget::new(197, true)),
                                );
                                values[5813] = Some(
                                    TermAction::Shift(ShiftTarget::new(182, false)),
                                );
                                values[5834] = Some(
                                    TermAction::Shift(ShiftTarget::new(196, false)),
                                );
                                values[5835] = Some(
                                    TermAction::Shift(ShiftTarget::new(183, true)),
                                );
                                values[5842] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[5843] = Some(
                                    TermAction::Shift(ShiftTarget::new(184, false)),
                                );
                                values[5846] = Some(
                                    TermAction::Shift(ShiftTarget::new(185, true)),
                                );
                                values[5848] = Some(
                                    TermAction::Shift(ShiftTarget::new(188, true)),
                                );
                                values[5854] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[5879] = Some(
                                    TermAction::Shift(ShiftTarget::new(191, true)),
                                );
                                values[5880] = Some(TermAction::Reduce(54));
                                values[5881] = Some(TermAction::Reduce(55));
                                values[5882] = Some(TermAction::Reduce(56));
                                values[5907] = Some(
                                    TermAction::Shift(ShiftTarget::new(186, false)),
                                );
                                values[5908] = Some(
                                    TermAction::Shift(ShiftTarget::new(187, true)),
                                );
                                values[5909] = Some(TermAction::Reduce(59));
                                values[5910] = Some(TermAction::Reduce(57));
                                values[5935] = Some(
                                    TermAction::Shift(ShiftTarget::new(189, false)),
                                );
                                values[5936] = Some(
                                    TermAction::Shift(ShiftTarget::new(190, true)),
                                );
                                values[5937] = Some(TermAction::Reduce(58));
                                values[5938] = Some(TermAction::Reduce(92));
                                values[5942] = Some(TermAction::Reduce(92));
                                values[5983] = Some(TermAction::Reduce(92));
                                values[5984] = Some(TermAction::Reduce(60));
                                values[5985] = Some(TermAction::Reduce(91));
                                values[5989] = Some(TermAction::Reduce(91));
                                values[6030] = Some(TermAction::Reduce(91));
                                values[6031] = Some(TermAction::Reduce(90));
                                values[6035] = Some(TermAction::Reduce(90));
                                values[6076] = Some(TermAction::Reduce(90));
                                values[6077] = Some(
                                    TermAction::Shift(ShiftTarget::new(198, false)),
                                );
                                values[6078] = Some(TermAction::Reduce(93));
                                values[6082] = Some(TermAction::Reduce(93));
                                values[6123] = Some(TermAction::Reduce(93));
                                values[6124] = Some(
                                    TermAction::Shift(ShiftTarget::new(200, true)),
                                );
                                values[6168] = Some(
                                    TermAction::Shift(ShiftTarget::new(202, true)),
                                );
                                values[6169] = Some(
                                    TermAction::Shift(ShiftTarget::new(201, false)),
                                );
                                values[6170] = Some(TermAction::Reduce(88));
                                values[6174] = Some(TermAction::Reduce(88));
                                values[6215] = Some(TermAction::Reduce(88));
                                values[6216] = Some(
                                    TermAction::Shift(ShiftTarget::new(203, false)),
                                );
                                values[6217] = Some(TermAction::Reduce(89));
                                values[6221] = Some(TermAction::Reduce(89));
                                values[6262] = Some(TermAction::Reduce(89));
                                values[6263] = Some(
                                    TermAction::Shift(ShiftTarget::new(205, false)),
                                );
                                values[6264] = Some(TermAction::Reduce(95));
                                values[6268] = Some(TermAction::Reduce(95));
                                values[6309] = Some(TermAction::Reduce(95));
                                values[6310] = Some(TermAction::Reduce(96));
                                values[6314] = Some(TermAction::Reduce(96));
                                values[6355] = Some(TermAction::Reduce(96));
                                values[6356] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, true)),
                                );
                                values[6360] = Some(
                                    TermAction::Shift(ShiftTarget::new(109, false)),
                                );
                                values[6401] = Some(TermAction::Reduce(173));
                                values[6402] = Some(TermAction::Reduce(174));
                                values[6403] = Some(
                                    TermAction::Shift(ShiftTarget::new(210, true)),
                                );
                                values
                            },
                            spans: &[
                                (0, 46, 1),
                                (1, 0, 5),
                                (6, 2, 14),
                                (20, 2, 1),
                                (21, 2, 1),
                                (22, 0, 45),
                                (67, 0, 45),
                                (112, 0, 45),
                                (157, 0, 45),
                                (202, 0, 45),
                                (247, 0, 0),
                                (247, 0, 20),
                                (267, 0, 45),
                                (312, 0, 45),
                                (357, 0, 45),
                                (402, 0, 45),
                                (447, 0, 45),
                                (492, 0, 45),
                                (537, 0, 45),
                                (582, 0, 45),
                                (627, 0, 44),
                                (671, 0, 45),
                                (716, 0, 21),
                                (737, 0, 21),
                                (758, 0, 44),
                                (802, 11, 34),
                                (836, 0, 21),
                                (857, 0, 21),
                                (878, 0, 44),
                                (922, 13, 32),
                                (954, 0, 21),
                                (975, 0, 21),
                                (996, 20, 1),
                                (997, 0, 45),
                                (1042, 0, 21),
                                (1063, 0, 21),
                                (1084, 0, 21),
                                (1105, 20, 1),
                                (1106, 0, 45),
                                (1151, 0, 45),
                                (1196, 9, 35),
                                (1231, 0, 20),
                                (1251, 18, 1),
                                (1252, 0, 45),
                                (1297, 0, 44),
                                (1341, 0, 45),
                                (1386, 0, 45),
                                (1431, 0, 45),
                                (1476, 0, 45),
                                (1521, 0, 45),
                                (1566, 0, 45),
                                (1611, 0, 45),
                                (1656, 0, 20),
                                (1676, 0, 45),
                                (1721, 0, 20),
                                (1741, 0, 44),
                                (1785, 3, 16),
                                (1801, 3, 16),
                                (1817, 0, 20),
                                (1837, 3, 16),
                                (1853, 18, 1),
                                (1854, 0, 45),
                                (1899, 9, 36),
                                (1935, 18, 27),
                                (1962, 18, 24),
                                (1986, 18, 1),
                                (1987, 18, 1),
                                (1988, 0, 45),
                                (2033, 18, 24),
                                (2057, 18, 1),
                                (2058, 0, 45),
                                (2103, 18, 1),
                                (2104, 0, 45),
                                (2149, 18, 1),
                                (2150, 0, 45),
                                (2195, 18, 1),
                                (2196, 0, 45),
                                (2241, 0, 45),
                                (2286, 0, 45),
                                (2331, 3, 42),
                                (2373, 0, 45),
                                (2418, 3, 42),
                                (2460, 0, 45),
                                (2505, 0, 45),
                                (2550, 0, 45),
                                (2595, 0, 45),
                                (2640, 3, 42),
                                (2682, 31, 14),
                                (2696, 0, 45),
                                (2741, 0, 45),
                                (2786, 0, 45),
                                (2831, 0, 45),
                                (2876, 3, 42),
                                (2918, 3, 42),
                                (2960, 10, 35),
                                (2995, 3, 42),
                                (3037, 3, 42),
                                (3079, 3, 42),
                                (3121, 3, 42),
                                (3163, 3, 42),
                                (3205, 3, 42),
                                (3247, 3, 42),
                                (3289, 3, 42),
                                (3331, 3, 42),
                                (3373, 3, 42),
                                (3415, 0, 46),
                                (3461, 38, 1),
                                (3462, 0, 46),
                                (3508, 3, 42),
                                (3550, 0, 45),
                                (3595, 38, 1),
                                (3596, 0, 46),
                                (3642, 0, 45),
                                (3687, 38, 1),
                                (3688, 0, 46),
                                (3734, 0, 39),
                                (3773, 0, 39),
                                (3812, 0, 39),
                                (3851, 38, 1),
                                (3852, 0, 46),
                                (3898, 0, 45),
                                (3943, 38, 1),
                                (3944, 0, 46),
                                (3990, 38, 1),
                                (3991, 0, 46),
                                (4037, 0, 45),
                                (4082, 0, 44),
                                (4126, 0, 46),
                                (4172, 0, 44),
                                (4216, 0, 44),
                                (4260, 0, 44),
                                (4304, 38, 1),
                                (4305, 0, 46),
                                (4351, 38, 1),
                                (4352, 0, 46),
                                (4398, 0, 45),
                                (4443, 16, 29),
                                (4472, 38, 1),
                                (4473, 0, 46),
                                (4519, 38, 1),
                                (4520, 0, 46),
                                (4566, 0, 45),
                                (4611, 38, 1),
                                (4612, 0, 46),
                                (4658, 38, 1),
                                (4659, 0, 46),
                                (4705, 0, 44),
                                (4749, 0, 46),
                                (4795, 38, 1),
                                (4796, 0, 46),
                                (4842, 0, 44),
                                (4886, 0, 46),
                                (4932, 38, 1),
                                (4933, 0, 46),
                                (4979, 0, 44),
                                (5023, 0, 46),
                                (5069, 38, 1),
                                (5070, 0, 46),
                                (5116, 0, 44),
                                (5160, 0, 46),
                                (5206, 38, 1),
                                (5207, 0, 46),
                                (5253, 38, 7),
                                (5260, 0, 46),
                                (5306, 38, 1),
                                (5307, 0, 46),
                                (5353, 0, 45),
                                (5398, 38, 1),
                                (5399, 0, 46),
                                (5445, 38, 1),
                                (5446, 0, 46),
                                (5492, 0, 45),
                                (5537, 38, 1),
                                (5538, 0, 46),
                                (5584, 38, 1),
                                (5585, 0, 46),
                                (5631, 0, 44),
                                (5675, 0, 46),
                                (5721, 38, 1),
                                (5722, 0, 46),
                                (5768, 0, 45),
                                (5813, 17, 22),
                                (5835, 0, 45),
                                (5880, 18, 1),
                                (5881, 18, 1),
                                (5882, 18, 26),
                                (5908, 11, 1),
                                (5909, 18, 1),
                                (5910, 18, 26),
                                (5936, 13, 1),
                                (5937, 18, 1),
                                (5938, 0, 0),
                                (5938, 0, 46),
                                (5984, 18, 1),
                                (5985, 0, 0),
                                (5985, 0, 46),
                                (6031, 0, 46),
                                (6077, 38, 1),
                                (6078, 0, 46),
                                (6124, 0, 45),
                                (6169, 38, 1),
                                (6170, 0, 46),
                                (6216, 38, 1),
                                (6217, 0, 46),
                                (6263, 38, 1),
                                (6264, 0, 46),
                                (6310, 0, 46),
                                (6356, 0, 46),
                                (6402, 45, 1),
                                (6403, 45, 1),
                                (6404, 0, 0),
                            ],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 282usize];
                                values[0] = Some(ShiftTarget::new(206, true));
                                values[12] = Some(ShiftTarget::new(207, false));
                                values[13] = Some(ShiftTarget::new(207, true));
                                values[14] = Some(ShiftTarget::new(209, true));
                                values[33] = Some(ShiftTarget::new(209, false));
                                values[34] = Some(ShiftTarget::new(4, true));
                                values[35] = Some(ShiftTarget::new(79, true));
                                values[36] = Some(ShiftTarget::new(108, true));
                                values[38] = Some(ShiftTarget::new(82, true));
                                values[40] = Some(ShiftTarget::new(39, true));
                                values[41] = Some(ShiftTarget::new(83, true));
                                values[48] = Some(ShiftTarget::new(84, true));
                                values[49] = Some(ShiftTarget::new(86, true));
                                values[50] = Some(ShiftTarget::new(39, true));
                                values[51] = Some(ShiftTarget::new(78, true));
                                values[52] = Some(ShiftTarget::new(39, true));
                                values[53] = Some(ShiftTarget::new(40, true));
                                values[54] = Some(ShiftTarget::new(39, true));
                                values[55] = Some(ShiftTarget::new(44, true));
                                values[69] = Some(ShiftTarget::new(54, true));
                                values[70] = Some(ShiftTarget::new(56, true));
                                values[71] = Some(ShiftTarget::new(57, true));
                                values[72] = Some(ShiftTarget::new(60, true));
                                values[73] = Some(ShiftTarget::new(19, true));
                                values[74] = Some(ShiftTarget::new(34, true));
                                values[88] = Some(ShiftTarget::new(35, true));
                                values[89] = Some(ShiftTarget::new(37, true));
                                values[90] = Some(ShiftTarget::new(36, true));
                                values[91] = Some(ShiftTarget::new(39, true));
                                values[92] = Some(ShiftTarget::new(62, true));
                                values[93] = Some(ShiftTarget::new(39, true));
                                values[94] = Some(ShiftTarget::new(53, true));
                                values[95] = Some(ShiftTarget::new(39, true));
                                values[96] = Some(ShiftTarget::new(55, true));
                                values[97] = Some(ShiftTarget::new(39, true));
                                values[98] = Some(ShiftTarget::new(44, true));
                                values[112] = Some(ShiftTarget::new(54, true));
                                values[113] = Some(ShiftTarget::new(59, true));
                                values[114] = Some(ShiftTarget::new(75, true));
                                values[115] = Some(ShiftTarget::new(66, true));
                                values[116] = Some(ShiftTarget::new(69, true));
                                values[117] = Some(ShiftTarget::new(81, true));
                                values[119] = Some(ShiftTarget::new(82, true));
                                values[121] = Some(ShiftTarget::new(39, true));
                                values[122] = Some(ShiftTarget::new(83, true));
                                values[129] = Some(ShiftTarget::new(84, true));
                                values[130] = Some(ShiftTarget::new(86, true));
                                values[131] = Some(ShiftTarget::new(85, true));
                                values[133] = Some(ShiftTarget::new(39, true));
                                values[134] = Some(ShiftTarget::new(83, true));
                                values[135] = Some(ShiftTarget::new(98, true));
                                values[148] = Some(ShiftTarget::new(99, true));
                                values[149] = Some(ShiftTarget::new(101, true));
                                values[150] = Some(ShiftTarget::new(93, true));
                                values[151] = Some(ShiftTarget::new(100, true));
                                values[152] = Some(ShiftTarget::new(104, true));
                                values[153] = Some(ShiftTarget::new(115, true));
                                values[174] = Some(ShiftTarget::new(116, true));
                                values[175] = Some(ShiftTarget::new(118, true));
                                values[176] = Some(ShiftTarget::new(117, true));
                                values[177] = Some(ShiftTarget::new(115, true));
                                values[198] = Some(ShiftTarget::new(116, true));
                                values[199] = Some(ShiftTarget::new(123, true));
                                values[200] = Some(ShiftTarget::new(128, true));
                                values[201] = Some(ShiftTarget::new(129, true));
                                values[202] = Some(ShiftTarget::new(131, true));
                                values[203] = Some(ShiftTarget::new(130, true));
                                values[204] = Some(ShiftTarget::new(137, true));
                                values[205] = Some(ShiftTarget::new(128, true));
                                values[206] = Some(ShiftTarget::new(129, true));
                                values[207] = Some(ShiftTarget::new(148, true));
                                values[208] = Some(ShiftTarget::new(128, true));
                                values[209] = Some(ShiftTarget::new(129, true));
                                values[210] = Some(ShiftTarget::new(152, true));
                                values[211] = Some(ShiftTarget::new(128, true));
                                values[212] = Some(ShiftTarget::new(129, true));
                                values[213] = Some(ShiftTarget::new(156, true));
                                values[214] = Some(ShiftTarget::new(128, true));
                                values[215] = Some(ShiftTarget::new(129, true));
                                values[216] = Some(ShiftTarget::new(160, true));
                                values[217] = Some(ShiftTarget::new(115, true));
                                values[238] = Some(ShiftTarget::new(116, true));
                                values[239] = Some(ShiftTarget::new(169, true));
                                values[240] = Some(ShiftTarget::new(128, true));
                                values[241] = Some(ShiftTarget::new(129, true));
                                values[242] = Some(ShiftTarget::new(178, true));
                                values[243] = Some(ShiftTarget::new(193, true));
                                values[247] = Some(ShiftTarget::new(194, true));
                                values[248] = Some(ShiftTarget::new(206, true));
                                values[260] = Some(ShiftTarget::new(207, false));
                                values[261] = Some(ShiftTarget::new(207, true));
                                values[281] = Some(ShiftTarget::new(208, true));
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
