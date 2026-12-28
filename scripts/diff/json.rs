
// ================================User Codes Begin================================

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 31
# of states: 87

0: Json -> Element
1: Value -> Object
2: Value -> Array
3: Value -> String
4: Value -> Number
5: Value -> "true"
6: Value -> "false"
7: Value -> "null"
8: Object -> '{' WS '}'
9: Object -> '{' Members '}'
10: Object -> '{' error '}'
11: Members -> Member
12: Members -> Member ',' Members
13: Member -> WS String WS ':' Element
14: Array -> '[' $sep(Element, ',', *) ']'
15: Element -> WS Value WS
16: String -> '"' Character* '"'
17: Character -> '\\' Escape
18: Character -> [' '-'\u{10ffff}']-'"'-'\\'
19: Escape -> '"'
20: Escape -> '\\'
21: Escape -> '/'
22: Escape -> 'b'
23: Escape -> 'f'
24: Escape -> 'n'
25: Escape -> 'r'
26: Escape -> 't'
27: Escape -> 'u' Hex Hex Hex Hex
28: Hex -> ['0'-'9']
29: Hex -> ['A'-'F']
30: Hex -> ['a'-'f']
31: Number -> Integer ('.', Digits)? Exponent
32: Integer -> ['0'-'9']
33: Integer -> ['1'-'9'] Digit+
34: Integer -> '-' ['0'-'9']
35: Integer -> '-' ['1'-'9'] Digit+
36: Exponent -> ""
37: Exponent -> 'E' Sign Digit+
38: Exponent -> 'e' Sign Digit+
39: Sign -> ""
40: Sign -> '+'
41: Sign -> '-'
42: WS -> ""
43: WS -> ' ' WS
44: WS -> ['\t', '\n', '\r'] WS
45: "true" -> 't' 'r' 'u' 'e'
46: "false" -> 'f' 'a' 'l' 's' 'e'
47: "null" -> 'n' 'u' 'l' 'l'
48: $sep(Element, ',', +) -> Element
49: $sep(Element, ',', +) -> $sep(Element, ',', +) ',' Element
50: $sep(Element, ',', *) -> $sep(Element, ',', +)
51: $sep(Element, ',', *) ->
52: Character+ -> Character
53: Character+ -> Character+ Character
54: Character* -> Character+
55: Character* ->
56: [' '-'\u{10ffff}']-'"'-'\\' -> ' '
57: [' '-'\u{10ffff}']-'"'-'\\' -> ['!', '#'-'*', ..., '~'-'\u{10ffff}']
58: [' '-'\u{10ffff}']-'"'-'\\' -> '+'
59: [' '-'\u{10ffff}']-'"'-'\\' -> ','
60: [' '-'\u{10ffff}']-'"'-'\\' -> '-'
61: [' '-'\u{10ffff}']-'"'-'\\' -> '.'
62: [' '-'\u{10ffff}']-'"'-'\\' -> '/'
63: [' '-'\u{10ffff}']-'"'-'\\' -> '0'
64: [' '-'\u{10ffff}']-'"'-'\\' -> ['1'-'9']
65: [' '-'\u{10ffff}']-'"'-'\\' -> ':'
66: [' '-'\u{10ffff}']-'"'-'\\' -> ['A'-'D', 'F']
67: [' '-'\u{10ffff}']-'"'-'\\' -> 'E'
68: [' '-'\u{10ffff}']-'"'-'\\' -> '['
69: [' '-'\u{10ffff}']-'"'-'\\' -> ']'
70: [' '-'\u{10ffff}']-'"'-'\\' -> 'a'
71: [' '-'\u{10ffff}']-'"'-'\\' -> 'b'
72: [' '-'\u{10ffff}']-'"'-'\\' -> ['c'-'d']
73: [' '-'\u{10ffff}']-'"'-'\\' -> 'e'
74: [' '-'\u{10ffff}']-'"'-'\\' -> 'f'
75: [' '-'\u{10ffff}']-'"'-'\\' -> 'l'
76: [' '-'\u{10ffff}']-'"'-'\\' -> 'n'
77: [' '-'\u{10ffff}']-'"'-'\\' -> 'r'
78: [' '-'\u{10ffff}']-'"'-'\\' -> 's'
79: [' '-'\u{10ffff}']-'"'-'\\' -> 't'
80: [' '-'\u{10ffff}']-'"'-'\\' -> 'u'
81: [' '-'\u{10ffff}']-'"'-'\\' -> '{'
82: [' '-'\u{10ffff}']-'"'-'\\' -> '}'
83: ['A'-'F'] -> ['A'-'D', 'F']
84: ['A'-'F'] -> 'E'
85: ['a'-'f'] -> 'a'
86: ['a'-'f'] -> 'b'
87: ['a'-'f'] -> ['c'-'d']
88: ['a'-'f'] -> 'e'
89: ['a'-'f'] -> 'f'
90: Digit+ -> ['0'-'9']
91: Digit+ -> Digit+ ['0'-'9']
92: ['0'-'9'] -> '0'
93: ['0'-'9'] -> ['1'-'9']
94: ('.', Digits) -> '.' Digit+
95: ('.', Digits)? -> ('.', Digits)
96: ('.', Digits)? ->
97: "" ->
98: Augmented -> VirtualStart(0) Json eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
///Parse `Json` with `Global` by default. Use `JsonContext::new(data)?` or `JsonContext::new_in(data, allocator)?`. Both report allocation failures. See [`ParseError`] and [`JsonDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type JsonContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = JsonDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
/// Depth-first parsing context. The allocator can be a borrowed handle.
pub type JsonDfsContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    __Data<__RustyLRAllocator>,
    JsonExtracter,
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
/// Error returned by parsing, including when using the default `Global` allocator.
///
/// Match `Failure::Syntax(error)` for [`SyntaxError`] diagnostics and
/// `Failure::Allocation(_)` if the search ran out of storage. Reset
/// the context before starting another parse. After `parse_all`
/// returns an iterator, check each item for a late allocation failure.
pub type ParseError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::Failure<
    SyntaxError<__RustyLRAllocator>,
>;
#[allow(unused_imports)]
use ::rusty_lr::parser::allocation::PushValue as _;
#[allow(dead_code)]
/// Input position and branch diagnostics carried by `Failure::Syntax`.
/// Its branch storage uses the same allocator as the context.
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    char,
    std::ops::Range<usize>,
    ::rusty_lr::DefaultReduceActionError,
    Vec<std::ops::Range<usize>>,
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
    TermClass0,
    TermClass1,
    TermClass2,
    TermClass3,
    TermClass4,
    TermClass5,
    TermClass6,
    TermClass7,
    TermClass8,
    TermClass9,
    TermClass10,
    TermClass11,
    TermClass12,
    TermClass13,
    TermClass14,
    TermClass15,
    TermClass16,
    TermClass17,
    TermClass18,
    TermClass19,
    TermClass20,
    TermClass21,
    TermClass22,
    TermClass23,
    TermClass24,
    TermClass25,
    TermClass26,
    TermClass27,
    TermClass28,
    TermClass29,
    TermClass30,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 34usize, "Terminal class index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::rusty_lr::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = char;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::TermClass0 => "['\\t', '\\n', '\\r']",
            TerminalClasses::TermClass1 => "' '",
            TerminalClasses::TermClass2 => "<Others>",
            TerminalClasses::TermClass3 => "['!', '#'-'*', ..., '~'-'\\u{10ffff}']",
            TerminalClasses::TermClass4 => "'/'",
            TerminalClasses::TermClass5 => "'b'",
            TerminalClasses::TermClass6 => "'f'",
            TerminalClasses::TermClass7 => "'n'",
            TerminalClasses::TermClass8 => "'r'",
            TerminalClasses::TermClass9 => "'t'",
            TerminalClasses::TermClass10 => "'+'",
            TerminalClasses::TermClass11 => "'-'",
            TerminalClasses::TermClass12 => "','",
            TerminalClasses::TermClass13 => "'.'",
            TerminalClasses::TermClass14 => "'0'",
            TerminalClasses::TermClass15 => "['1'-'9']",
            TerminalClasses::TermClass16 => "':'",
            TerminalClasses::TermClass17 => "['A'-'D', 'F']",
            TerminalClasses::TermClass18 => "'E'",
            TerminalClasses::TermClass19 => "'e'",
            TerminalClasses::TermClass20 => "'['",
            TerminalClasses::TermClass21 => "']'",
            TerminalClasses::TermClass22 => "'a'",
            TerminalClasses::TermClass23 => "['c'-'d']",
            TerminalClasses::TermClass24 => "'l'",
            TerminalClasses::TermClass25 => "'s'",
            TerminalClasses::TermClass26 => "'u'",
            TerminalClasses::TermClass27 => "'{'",
            TerminalClasses::TermClass28 => "'}'",
            TerminalClasses::TermClass29 => "'\"'",
            TerminalClasses::TermClass30 => "'\\\\'",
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
        static ASCII_TO_CLASS: [u8; 128] = [
            2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 0u8, 0u8, 2u8, 2u8, 0u8, 2u8,
            2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8, 2u8,
            2u8, 2u8, 1u8, 3u8, 29u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 10u8, 12u8,
            11u8, 13u8, 4u8, 14u8, 15u8, 15u8, 15u8, 15u8, 15u8, 15u8, 15u8, 15u8, 15u8,
            16u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 17u8, 17u8, 17u8, 17u8, 18u8, 17u8, 3u8,
            3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8, 3u8,
            3u8, 3u8, 3u8, 3u8, 20u8, 30u8, 21u8, 3u8, 3u8, 3u8, 22u8, 5u8, 23u8, 23u8,
            19u8, 6u8, 3u8, 3u8, 3u8, 3u8, 3u8, 24u8, 3u8, 7u8, 3u8, 3u8, 3u8, 8u8, 25u8,
            9u8, 26u8, 3u8, 3u8, 3u8, 3u8, 3u8, 27u8, 3u8, 28u8, 3u8, 3u8,
        ];
        let code = *terminal as u32;
        if code < 128 {
            Self::from_usize(ASCII_TO_CLASS[code as usize] as usize)
        } else {
            #[allow(unreachable_patterns)]
            match terminal {
                '\u{80}'..='\u{10ffff}' => TerminalClasses::TermClass3,
                _ => TerminalClasses::TermClass2,
            }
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
    Json,
    Value,
    Object,
    Members,
    Member,
    Array,
    Element,
    String,
    Character,
    Escape,
    Hex,
    Number,
    Integer,
    Exponent,
    Sign,
    WS,
    _LiteralString22,
    _LiteralString23,
    _LiteralString24,
    _ElementSepPlus25,
    _ElementSepStar26,
    _CharacterPlus27,
    _CharacterStar28,
    _TermSet29,
    _TermSet30,
    _TermSet31,
    _DigitPlus32,
    _TermSet33,
    _Group34,
    __Group34Question35,
    _LiteralString36,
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
            NonTerminals::Json => "Json",
            NonTerminals::Value => "Value",
            NonTerminals::Object => "Object",
            NonTerminals::Members => "Members",
            NonTerminals::Member => "Member",
            NonTerminals::Array => "Array",
            NonTerminals::Element => "Element",
            NonTerminals::String => "String",
            NonTerminals::Character => "Character",
            NonTerminals::Escape => "Escape",
            NonTerminals::Hex => "Hex",
            NonTerminals::Number => "Number",
            NonTerminals::Integer => "Integer",
            NonTerminals::Exponent => "Exponent",
            NonTerminals::Sign => "Sign",
            NonTerminals::WS => "WS",
            NonTerminals::_LiteralString22 => "\"true\"",
            NonTerminals::_LiteralString23 => "\"false\"",
            NonTerminals::_LiteralString24 => "\"null\"",
            NonTerminals::_ElementSepPlus25 => "$sep(Element, ',', +)",
            NonTerminals::_ElementSepStar26 => "$sep(Element, ',', *)",
            NonTerminals::_CharacterPlus27 => "Character+",
            NonTerminals::_CharacterStar28 => "Character*",
            NonTerminals::_TermSet29 => "[' '-'\\u{10ffff}']-'\"'-'\\\\'",
            NonTerminals::_TermSet30 => "['A'-'F']",
            NonTerminals::_TermSet31 => "['a'-'f']",
            NonTerminals::_DigitPlus32 => "Digit+",
            NonTerminals::_TermSet33 => "['0'-'9']",
            NonTerminals::_Group34 => "('.', Digits)",
            NonTerminals::__Group34Question35 => "('.', Digits)?",
            NonTerminals::_LiteralString36 => "\"\"",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Json => None,
            NonTerminals::Value => None,
            NonTerminals::Object => None,
            NonTerminals::Members => None,
            NonTerminals::Member => None,
            NonTerminals::Array => None,
            NonTerminals::Element => None,
            NonTerminals::String => None,
            NonTerminals::Character => None,
            NonTerminals::Escape => None,
            NonTerminals::Hex => None,
            NonTerminals::Number => None,
            NonTerminals::Integer => None,
            NonTerminals::Exponent => None,
            NonTerminals::Sign => None,
            NonTerminals::WS => None,
            NonTerminals::_LiteralString22 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::LiteralString)
            }
            NonTerminals::_LiteralString23 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::LiteralString)
            }
            NonTerminals::_LiteralString24 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::LiteralString)
            }
            NonTerminals::_ElementSepPlus25 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ElementSepStar26 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_CharacterPlus27 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_CharacterStar28 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_TermSet29 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::_TermSet30 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::_TermSet31 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::_DigitPlus32 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TermSet33 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::_Group34 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group34Question35 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_LiteralString36 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::LiteralString)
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
pub enum __RustyLRData<__RustyLRAllocator> {
    __Allocator(
        ::core::convert::Infallible,
        ::core::marker::PhantomData<__RustyLRAllocator>,
    ),
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<__RustyLRAllocator>;
pub type Data = __Data<::rusty_lr::__prelude::Global>;
impl<__RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy> ::core::fmt::Debug
for __Data<__RustyLRAllocator> {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        match self {
            Self::__Allocator(never, _) => match *never {}
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct JsonExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for JsonExtracter {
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
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> __Data<__RustyLRAllocator> {
    ///Object -> '{' error '}'
    #[inline]
    fn reduce_Object_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut Vec<std::ops::Range<usize>>,
        __rustylr_location0: &mut std::ops::Range<usize>,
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
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr::Location>::new(::core::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                data.push(__rustylr_location_error.clone());
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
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
                Self::Empty => Self::Empty,
                Self::__Allocator(never, _) => match *never {}
            },
        )
    }
    type Term = char;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = Vec<std::ops::Range<usize>>;
    type Location = std::ops::Range<usize>;
    const ELIDE_NOOP_LOCATION_STACK: bool = <std::ops::Range<
        usize,
    > as ::rusty_lr::Location>::IS_NOOP;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(
        term: Self::Term,
        allocator: Self::Allocator,
    ) -> ::rusty_lr::parser::allocation::AllocResult<Self> {
        Ok(Self::Empty)
    }
    #[inline]
    fn reduce_action(
        data_stack: &mut Vec<Self, __RustyLRAllocator>,
        location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        push_data: bool,
        rule_index: usize,
        lookahead: &::rusty_lr::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), ::rusty_lr::parser::Failure<Self::ReduceActionError>> {
        match rule_index {
            10usize => {
                Self::reduce_Object_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            51usize | 55usize | 96usize | 97usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            11usize | 48usize | 50usize | 52usize | 54usize | 90usize | 93usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            17usize | 33usize | 34usize | 43usize | 44usize | 53usize | 91usize
            | 94usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                let new_len = data_stack.len() - 2usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            8usize | 9usize | 12usize | 14usize | 15usize | 16usize | 31usize | 35usize
            | 37usize | 38usize | 49usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 3usize);
                }
                let new_len = data_stack.len() - 3usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            45usize | 47usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 4usize);
                }
                let new_len = data_stack.len() - 4usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            13usize | 27usize | 46usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 5usize);
                }
                let new_len = data_stack.len() - 5usize;
                data_stack.truncate(new_len + 1);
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
    fn planned_list_fold(rule_index: usize) -> ::rusty_lr::parser::table::FoldAction {
        match rule_index {
            48usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108912u32),
            49usize => ::rusty_lr::parser::table::FoldAction::from_packed(50397233u32),
            52usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108916u32),
            53usize => ::rusty_lr::parser::table::FoldAction::from_packed(50331701u32),
            90usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108954u32),
            91usize => ::rusty_lr::parser::table::FoldAction::from_packed(50331739u32),
            _ => ::rusty_lr::parser::table::FoldAction::None,
        }
    }
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr::parser::table::FlatActions<u8, u8, 34usize, 32usize, false>,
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
            0, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 3, 3, 4, 5, 6, 7, 8, 8, 9, 9, 9, 9, 9, 9, 9,
            9, 9, 10, 10, 10, 11, 12, 12, 12, 12, 13, 13, 13, 14, 14, 14, 15, 15, 15, 16,
            17, 18, 19, 19, 20, 20, 21, 21, 22, 22, 23, 23, 23, 23, 23, 23, 23, 23, 23,
            23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 24,
            24, 25, 25, 25, 25, 25, 26, 26, 27, 27, 28, 29, 29, 30, 31,
        ],
        rule_lengths: &[
            1, 1, 1, 1, 1, 1, 1, 1, 3, 3, 3, 1, 3, 5, 3, 3, 3, 2, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 5, 1, 1, 1, 3, 1, 2, 2, 3, 1, 3, 3, 1, 1, 1, 1, 2, 2, 4, 5, 4, 1, 3, 1, 0,
            1, 2, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 2, 1, 0, 0, 3,
        ],
        shift_term_data: &[
            2147516449, 65536, 98305, 65536, 98305, 65536, 98305, 2147713056, 294918,
            360455, 425993, 491531, 2293774, 688143, 753684, 1015835, 1441821, 655374,
            524303, 622606, 622607, 589838, 589839, 622606, 622607, 589838, 589839,
            65536, 98305, 294918, 360455, 425993, 491531, 2293774, 688143, 753684,
            1015835, 1441821, 884748, 65536, 98305, 983061, 1048576, 1081345, 2148597791,
            1048576, 1081345, 1048576, 1081345, 1146908, 1212444, 1277964, 1310720,
            1343489, 1310720, 1343489, 1310720, 1343489, 1441821, 1703937, 1703939,
            1703940, 1703941, 1703942, 1703943, 1703944, 1703945, 1703946, 1703947,
            1703948, 1703949, 1703950, 1703951, 1703952, 1703953, 1703954, 1703955,
            1703956, 1703957, 1703958, 1703959, 1703960, 1703961, 1703962, 1703963,
            1703964, 1474590, 1671172, 1671173, 1671174, 1671175, 1671176, 1671177,
            1507354, 1671197, 1671198, 1540101, 1540102, 1540110, 1540111, 1540113,
            1540114, 1540115, 1540118, 1540119, 1572869, 1572870, 1572878, 1572879,
            1572881, 1572882, 1572883, 1572886, 1572887, 1605637, 1605638, 1605646,
            1605647, 1605649, 1605650, 1605651, 1605654, 1605655, 1638405, 1638406,
            1638414, 1638415, 1638417, 1638418, 1638419, 1638422, 1638423, 1769473,
            1769475, 1769476, 1769477, 1769478, 1769479, 1769480, 1769481, 1769482,
            1769483, 1769484, 1769485, 1769486, 1769487, 1769488, 1769489, 1769490,
            1769491, 1769492, 1769493, 1769494, 1769495, 1769496, 1769497, 1769498,
            1769499, 1769500, 1474590, 1835037, 1900544, 1933313, 1900544, 1933313,
            1900544, 1933313, 1998864, 65536, 98305, 294918, 360455, 425993, 491531,
            2293774, 688143, 753684, 1015835, 1441821, 2129948, 1441821, 2195456,
            2228225, 2195456, 2228225, 2195456, 2228225, 2326541, 622606, 622607, 589838,
            589839, 2424850, 2523155, 2457610, 2457611, 622606, 622607, 589838, 589839,
            2555914, 2555915, 622606, 622607, 589838, 589839, 2686976, 2719745, 2686976,
            2719745, 2686976, 2719745, 2785280, 2818049, 2785280, 2818049, 2785280,
            2818049,
        ],
        shift_term_offsets: &[
            0, 1, 3, 5, 7, 7, 7, 8, 8, 17, 17, 17, 17, 17, 17, 17, 19, 21, 23, 23, 23,
            23, 25, 27, 29, 29, 38, 39, 41, 41, 42, 42, 45, 47, 49, 50, 50, 51, 51, 52,
            54, 56, 58, 58, 59, 87, 96, 105, 114, 123, 132, 132, 132, 132, 160, 160, 161,
            161, 163, 165, 167, 168, 170, 170, 179, 181, 181, 183, 185, 187, 187, 188,
            190, 192, 194, 196, 198, 200, 202, 204, 206, 206, 208, 210, 212, 214, 216,
            218,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2147680256, 196614, 2147745807, 262174, 2147647503, 163870, 2147614735,
            131102, 2150236161, 2752514, 2752517, 2752519, 2752523, 2149777420, 2752528,
            2752529, 2752530, 2293787, 2148139035, 2148040730, 2148106267, 2148073499,
            2148204570, 2148106267, 2148073499, 2148270086, 2148302863, 2148335635,
            2148433940, 819230, 2150137857, 2654210, 2654213, 2654215, 2654219,
            2149777420, 2654224, 2654225, 2654226, 2293787, 2148401158, 2148302863,
            819230, 2148663299, 2148728836, 2149580815, 2097182, 2147647503, 163870,
            2147614735, 131102, 2148859907, 2148728836, 2148892687, 1409054, 2147647503,
            163870, 2147614735, 131102, 2149351431, 2149187592, 2149220373, 2149285910,
            1703959, 2149154825, 2149023754, 1540120, 1540121, 1540123, 2149056522,
            1572888, 1572889, 1572891, 2149089290, 1605656, 1605657, 1605659, 2149122058,
            1638424, 1638425, 1638427, 2149253128, 1769495, 2149449743, 1966110,
            2147647503, 163870, 2147614735, 131102, 2149515270, 2149548047, 2064414,
            2149646337, 2162690, 2162693, 2162695, 2162699, 2149777420, 2162704, 2162705,
            2162706, 2293787, 2149351431, 2149744655, 2261022, 2147647503, 163870,
            2147614735, 131102, 2392092, 2149875741, 2149842970, 2148106267, 2148073499,
            2150105101, 2621470, 2149941262, 2457630, 2149974042, 2148106267, 2148073499,
            2150039566, 2555934, 2150072346, 2148106267, 2148073499, 2149744655, 2261022,
            2147647503, 163870, 2147614735, 131102, 2149744655, 2261022, 2147647503,
            163870, 2147614735, 131102,
        ],
        shift_nonterm_offsets: &[
            0, 0, 4, 6, 8, 8, 8, 8, 8, 18, 18, 18, 18, 18, 18, 18, 19, 21, 22, 22, 22,
            22, 24, 25, 30, 30, 40, 40, 43, 43, 43, 43, 47, 49, 51, 51, 51, 51, 51, 51,
            55, 57, 59, 59, 60, 64, 65, 69, 73, 77, 81, 81, 81, 81, 83, 83, 83, 83, 85,
            87, 89, 89, 92, 92, 102, 103, 103, 105, 107, 109, 109, 111, 113, 114, 116,
            118, 120, 121, 123, 125, 126, 126, 128, 130, 132, 134, 136, 138,
        ],
        reduce_data: &[
            6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1, 97, 27,
            1, 97, 29, 1, 97, 6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1,
            97, 20, 1, 97, 27, 1, 97, 29, 1, 97, 6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97,
            14, 1, 97, 15, 1, 97, 20, 1, 97, 27, 1, 97, 29, 1, 97, 6, 1, 43, 7, 1, 43, 9,
            1, 43, 11, 1, 43, 12, 1, 43, 14, 1, 43, 15, 1, 43, 16, 1, 43, 20, 1, 43, 21,
            1, 43, 27, 1, 43, 28, 1, 43, 29, 1, 43, 32, 1, 43, 6, 1, 44, 7, 1, 44, 9, 1,
            44, 11, 1, 44, 12, 1, 44, 14, 1, 44, 15, 1, 44, 16, 1, 44, 20, 1, 44, 21, 1,
            44, 27, 1, 44, 28, 1, 44, 29, 1, 44, 32, 1, 44, 0, 1, 46, 1, 1, 46, 12, 1,
            46, 21, 1, 46, 28, 1, 46, 32, 1, 46, 0, 1, 47, 1, 1, 47, 12, 1, 47, 21, 1,
            47, 28, 1, 47, 32, 1, 47, 0, 1, 45, 1, 1, 45, 12, 1, 45, 21, 1, 45, 28, 1,
            45, 32, 1, 45, 0, 1, 93, 1, 1, 93, 12, 1, 93, 13, 1, 93, 18, 1, 93, 19, 1,
            93, 21, 1, 93, 28, 1, 93, 32, 1, 93, 0, 1, 35, 1, 1, 35, 12, 1, 35, 13, 1,
            35, 18, 1, 35, 19, 1, 35, 21, 1, 35, 28, 1, 35, 32, 1, 35, 0, 1, 91, 1, 1,
            91, 12, 1, 91, 13, 1, 91, 14, 1, 91, 15, 1, 91, 18, 1, 91, 19, 1, 91, 21, 1,
            91, 28, 1, 91, 32, 1, 91, 0, 1, 90, 1, 1, 90, 12, 1, 90, 13, 1, 90, 14, 1,
            90, 15, 1, 90, 18, 1, 90, 19, 1, 90, 21, 1, 90, 28, 1, 90, 32, 1, 90, 0, 1,
            34, 1, 1, 34, 12, 1, 34, 13, 1, 34, 18, 1, 34, 19, 1, 34, 21, 1, 34, 28, 1,
            34, 32, 1, 34, 0, 1, 93, 1, 1, 93, 12, 1, 93, 13, 1, 93, 18, 1, 93, 19, 1,
            93, 21, 1, 93, 28, 1, 93, 32, 1, 93, 0, 1, 33, 1, 1, 33, 12, 1, 33, 13, 1,
            33, 18, 1, 33, 19, 1, 33, 21, 1, 33, 28, 1, 33, 32, 1, 33, 6, 1, 97, 7, 1,
            97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1, 97, 21, 1, 51, 27, 1,
            97, 29, 1, 97, 12, 1, 48, 21, 1, 48, 21, 1, 50, 6, 1, 97, 7, 1, 97, 9, 1, 97,
            11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1, 97, 27, 1, 97, 29, 1, 97, 12, 1, 49,
            21, 1, 49, 0, 1, 14, 1, 1, 14, 12, 1, 14, 21, 1, 14, 28, 1, 14, 32, 1, 14,
            28, 1, 97, 29, 1, 97, 28, 1, 97, 29, 1, 97, 28, 1, 97, 29, 1, 97, 0, 1, 10,
            1, 1, 10, 12, 1, 10, 21, 1, 10, 28, 1, 10, 32, 1, 10, 0, 1, 9, 1, 1, 9, 12,
            1, 9, 21, 1, 9, 28, 1, 9, 32, 1, 9, 28, 1, 11, 29, 1, 97, 29, 1, 97, 29, 1,
            97, 28, 1, 12, 29, 1, 55, 1, 1, 27, 3, 1, 27, 4, 1, 27, 5, 1, 27, 6, 1, 27,
            7, 1, 27, 8, 1, 27, 9, 1, 27, 10, 1, 27, 11, 1, 27, 12, 1, 27, 13, 1, 27, 14,
            1, 27, 15, 1, 27, 16, 1, 27, 17, 1, 27, 18, 1, 27, 19, 1, 27, 20, 1, 27, 21,
            1, 27, 22, 1, 27, 23, 1, 27, 24, 1, 27, 25, 1, 27, 26, 1, 27, 27, 1, 27, 28,
            1, 27, 29, 1, 27, 30, 1, 27, 1, 1, 17, 3, 1, 17, 4, 1, 17, 5, 1, 17, 6, 1,
            17, 7, 1, 17, 8, 1, 17, 9, 1, 17, 10, 1, 17, 11, 1, 17, 12, 1, 17, 13, 1, 17,
            14, 1, 17, 15, 1, 17, 16, 1, 17, 17, 1, 17, 18, 1, 17, 19, 1, 17, 20, 1, 17,
            21, 1, 17, 22, 1, 17, 23, 1, 17, 24, 1, 17, 25, 1, 17, 26, 1, 17, 27, 1, 17,
            28, 1, 17, 29, 1, 17, 30, 1, 17, 1, 1, 52, 3, 1, 52, 4, 1, 52, 5, 1, 52, 6,
            1, 52, 7, 1, 52, 8, 1, 52, 9, 1, 52, 10, 1, 52, 11, 1, 52, 12, 1, 52, 13, 1,
            52, 14, 1, 52, 15, 1, 52, 16, 1, 52, 17, 1, 52, 18, 1, 52, 19, 1, 52, 20, 1,
            52, 21, 1, 52, 22, 1, 52, 23, 1, 52, 24, 1, 52, 25, 1, 52, 26, 1, 52, 27, 1,
            52, 28, 1, 52, 29, 1, 52, 30, 1, 52, 29, 1, 54, 1, 1, 53, 3, 1, 53, 4, 1, 53,
            5, 1, 53, 6, 1, 53, 7, 1, 53, 8, 1, 53, 9, 1, 53, 10, 1, 53, 11, 1, 53, 12,
            1, 53, 13, 1, 53, 14, 1, 53, 15, 1, 53, 16, 1, 53, 17, 1, 53, 18, 1, 53, 19,
            1, 53, 20, 1, 53, 21, 1, 53, 22, 1, 53, 23, 1, 53, 24, 1, 53, 25, 1, 53, 26,
            1, 53, 27, 1, 53, 28, 1, 53, 29, 1, 53, 30, 1, 53, 0, 1, 16, 1, 1, 16, 12, 1,
            16, 16, 1, 16, 21, 1, 16, 28, 1, 16, 32, 1, 16, 16, 1, 97, 16, 1, 97, 16, 1,
            97, 6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1, 97,
            27, 1, 97, 29, 1, 97, 12, 1, 13, 28, 1, 13, 0, 1, 8, 1, 1, 8, 12, 1, 8, 21,
            1, 8, 28, 1, 8, 32, 1, 8, 12, 1, 97, 28, 1, 97, 12, 1, 97, 28, 1, 97, 12, 1,
            97, 28, 1, 97, 12, 1, 15, 21, 1, 15, 28, 1, 15, 32, 1, 15, 0, 1, 96, 1, 1,
            96, 12, 1, 96, 18, 1, 96, 19, 1, 96, 21, 1, 96, 28, 1, 96, 32, 1, 96, 0, 1,
            94, 1, 1, 94, 12, 1, 94, 18, 1, 94, 19, 1, 94, 21, 1, 94, 28, 1, 94, 32, 1,
            94, 0, 1, 97, 1, 1, 97, 12, 1, 97, 21, 1, 97, 28, 1, 97, 32, 1, 97, 14, 1,
            97, 15, 1, 97, 0, 1, 37, 1, 1, 37, 12, 1, 37, 21, 1, 37, 28, 1, 37, 32, 1,
            37, 14, 1, 97, 15, 1, 97, 0, 1, 38, 1, 1, 38, 12, 1, 38, 21, 1, 38, 28, 1,
            38, 32, 1, 38, 0, 1, 31, 1, 1, 31, 12, 1, 31, 21, 1, 31, 28, 1, 31, 32, 1,
            31, 12, 1, 97, 21, 1, 97, 12, 1, 97, 21, 1, 97, 12, 1, 97, 21, 1, 97, 32, 1,
            97, 32, 1, 97, 32, 1, 97,
        ],
        reduce_offsets: &[
            0, 0, 27, 54, 81, 123, 165, 165, 165, 165, 165, 183, 183, 201, 201, 219, 219,
            246, 273, 306, 339, 366, 393, 420, 450, 456, 456, 459, 486, 492, 492, 510,
            516, 522, 528, 528, 546, 546, 564, 567, 570, 573, 576, 579, 579, 582, 582,
            582, 582, 582, 582, 669, 756, 843, 846, 933, 933, 954, 957, 960, 963, 963,
            990, 996, 996, 996, 1014, 1020, 1026, 1032, 1044, 1068, 1068, 1092, 1110,
            1116, 1116, 1134, 1140, 1140, 1158, 1176, 1182, 1188, 1194, 1197, 1200, 1203,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = char;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u8;
    type ReduceRules = u8;
    type Tables = Tables;
    const ERROR_USED: bool = true;
    const HAS_CONFLICTS: bool = false;
    const HAS_CHAINS: bool = true;
    const HAS_TERMINAL_FOLDS: bool = false;
    const DIRECT: Option<::rusty_lr::parser::table::DirectTables> = {
        static ACTIONS: [u32; 2958usize] = Parser::__ROWS.actions::<2958usize>(34usize);
        static GOTOS: [u16; 2784usize] = Parser::__ROWS.gotos::<2784usize>(32usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 34usize,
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
            }; 99usize];
            let mut i = 0;
            while i < 99usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 87usize];
            states[7usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[9, 10, 4, 11, 12, 3, 13, 14, 3];
            const STEPS: &[u16] = &[22, 24, 25, 19, 26, 24, 24, 8, 26, 19];
            let mut steps = [ChainStep {
                expected: TerminalClasses::from_usize(0),
                target: ShiftTarget::new(0, false),
                next_offset: 0,
            }; 10usize];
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
                    use ::rusty_lr::parser::table::{
                        FlatActions, FoldAction, StaticRows, StaticRules, TermAction,
                    };
                    FlatActions {
                        terms: StaticRows {
                            values: &{
                                let mut values = [const { None }; 2958usize];
                                values[33] = Some(
                                    TermAction::Shift(ShiftTarget::new(1, true)),
                                );
                                values[34] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[35] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[40] = Some(TermAction::Reduce(97));
                                values[41] = Some(TermAction::Reduce(97));
                                values[43] = Some(TermAction::Reduce(97));
                                values[45] = Some(TermAction::Reduce(97));
                                values[48] = Some(TermAction::Reduce(97));
                                values[49] = Some(TermAction::Reduce(97));
                                values[54] = Some(TermAction::Reduce(97));
                                values[61] = Some(TermAction::Reduce(97));
                                values[63] = Some(TermAction::Reduce(97));
                                values[68] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[69] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[74] = Some(TermAction::Reduce(97));
                                values[75] = Some(TermAction::Reduce(97));
                                values[77] = Some(TermAction::Reduce(97));
                                values[79] = Some(TermAction::Reduce(97));
                                values[82] = Some(TermAction::Reduce(97));
                                values[83] = Some(TermAction::Reduce(97));
                                values[88] = Some(TermAction::Reduce(97));
                                values[95] = Some(TermAction::Reduce(97));
                                values[97] = Some(TermAction::Reduce(97));
                                values[102] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[103] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[108] = Some(TermAction::Reduce(97));
                                values[109] = Some(TermAction::Reduce(97));
                                values[111] = Some(TermAction::Reduce(97));
                                values[113] = Some(TermAction::Reduce(97));
                                values[116] = Some(TermAction::Reduce(97));
                                values[117] = Some(TermAction::Reduce(97));
                                values[122] = Some(TermAction::Reduce(97));
                                values[129] = Some(TermAction::Reduce(97));
                                values[131] = Some(TermAction::Reduce(97));
                                values[142] = Some(TermAction::Reduce(43));
                                values[143] = Some(TermAction::Reduce(43));
                                values[145] = Some(TermAction::Reduce(43));
                                values[147] = Some(TermAction::Reduce(43));
                                values[148] = Some(TermAction::Reduce(43));
                                values[150] = Some(TermAction::Reduce(43));
                                values[151] = Some(TermAction::Reduce(43));
                                values[152] = Some(TermAction::Reduce(43));
                                values[156] = Some(TermAction::Reduce(43));
                                values[157] = Some(TermAction::Reduce(43));
                                values[163] = Some(TermAction::Reduce(43));
                                values[164] = Some(TermAction::Reduce(43));
                                values[165] = Some(TermAction::Reduce(43));
                                values[168] = Some(TermAction::Reduce(43));
                                values[176] = Some(TermAction::Reduce(44));
                                values[177] = Some(TermAction::Reduce(44));
                                values[179] = Some(TermAction::Reduce(44));
                                values[181] = Some(TermAction::Reduce(44));
                                values[182] = Some(TermAction::Reduce(44));
                                values[184] = Some(TermAction::Reduce(44));
                                values[185] = Some(TermAction::Reduce(44));
                                values[186] = Some(TermAction::Reduce(44));
                                values[190] = Some(TermAction::Reduce(44));
                                values[191] = Some(TermAction::Reduce(44));
                                values[197] = Some(TermAction::Reduce(44));
                                values[198] = Some(TermAction::Reduce(44));
                                values[199] = Some(TermAction::Reduce(44));
                                values[202] = Some(TermAction::Reduce(44));
                                values[236] = Some(
                                    TermAction::Shift(ShiftTarget::new(7, true)),
                                );
                                values[278] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[279] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[281] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[283] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[286] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[287] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[292] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[299] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, false)),
                                );
                                values[301] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[340] = Some(TermAction::Reduce(46));
                                values[341] = Some(TermAction::Reduce(46));
                                values[352] = Some(TermAction::Reduce(46));
                                values[361] = Some(TermAction::Reduce(46));
                                values[368] = Some(TermAction::Reduce(46));
                                values[372] = Some(TermAction::Reduce(46));
                                values[408] = Some(TermAction::Reduce(47));
                                values[409] = Some(TermAction::Reduce(47));
                                values[420] = Some(TermAction::Reduce(47));
                                values[429] = Some(TermAction::Reduce(47));
                                values[436] = Some(TermAction::Reduce(47));
                                values[440] = Some(TermAction::Reduce(47));
                                values[476] = Some(TermAction::Reduce(45));
                                values[477] = Some(TermAction::Reduce(45));
                                values[488] = Some(TermAction::Reduce(45));
                                values[497] = Some(TermAction::Reduce(45));
                                values[504] = Some(TermAction::Reduce(45));
                                values[508] = Some(TermAction::Reduce(45));
                                values[524] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[525] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[544] = Some(TermAction::Reduce(93));
                                values[545] = Some(TermAction::Reduce(93));
                                values[556] = Some(TermAction::Reduce(93));
                                values[557] = Some(TermAction::Reduce(93));
                                values[558] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[559] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[562] = Some(TermAction::Reduce(93));
                                values[563] = Some(TermAction::Reduce(93));
                                values[565] = Some(TermAction::Reduce(93));
                                values[572] = Some(TermAction::Reduce(93));
                                values[576] = Some(TermAction::Reduce(93));
                                values[578] = Some(TermAction::Reduce(35));
                                values[579] = Some(TermAction::Reduce(35));
                                values[590] = Some(TermAction::Reduce(35));
                                values[591] = Some(TermAction::Reduce(35));
                                values[592] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[593] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[596] = Some(TermAction::Reduce(35));
                                values[597] = Some(TermAction::Reduce(35));
                                values[599] = Some(TermAction::Reduce(35));
                                values[606] = Some(TermAction::Reduce(35));
                                values[610] = Some(TermAction::Reduce(35));
                                values[612] = Some(TermAction::Reduce(91));
                                values[613] = Some(TermAction::Reduce(91));
                                values[624] = Some(TermAction::Reduce(91));
                                values[625] = Some(TermAction::Reduce(91));
                                values[626] = Some(TermAction::Reduce(91));
                                values[627] = Some(TermAction::Reduce(91));
                                values[630] = Some(TermAction::Reduce(91));
                                values[631] = Some(TermAction::Reduce(91));
                                values[633] = Some(TermAction::Reduce(91));
                                values[640] = Some(TermAction::Reduce(91));
                                values[644] = Some(TermAction::Reduce(91));
                                values[646] = Some(TermAction::Reduce(90));
                                values[647] = Some(TermAction::Reduce(90));
                                values[658] = Some(TermAction::Reduce(90));
                                values[659] = Some(TermAction::Reduce(90));
                                values[660] = Some(TermAction::Reduce(90));
                                values[661] = Some(TermAction::Reduce(90));
                                values[664] = Some(TermAction::Reduce(90));
                                values[665] = Some(TermAction::Reduce(90));
                                values[667] = Some(TermAction::Reduce(90));
                                values[674] = Some(TermAction::Reduce(90));
                                values[678] = Some(TermAction::Reduce(90));
                                values[680] = Some(TermAction::Reduce(34));
                                values[681] = Some(TermAction::Reduce(34));
                                values[692] = Some(TermAction::Reduce(34));
                                values[693] = Some(TermAction::Reduce(34));
                                values[698] = Some(TermAction::Reduce(34));
                                values[699] = Some(TermAction::Reduce(34));
                                values[701] = Some(TermAction::Reduce(34));
                                values[708] = Some(TermAction::Reduce(34));
                                values[712] = Some(TermAction::Reduce(34));
                                values[714] = Some(TermAction::Reduce(93));
                                values[715] = Some(TermAction::Reduce(93));
                                values[726] = Some(TermAction::Reduce(93));
                                values[727] = Some(TermAction::Reduce(93));
                                values[728] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[729] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[732] = Some(TermAction::Reduce(93));
                                values[733] = Some(TermAction::Reduce(93));
                                values[735] = Some(TermAction::Reduce(93));
                                values[742] = Some(TermAction::Reduce(93));
                                values[746] = Some(TermAction::Reduce(93));
                                values[748] = Some(TermAction::Reduce(33));
                                values[749] = Some(TermAction::Reduce(33));
                                values[760] = Some(TermAction::Reduce(33));
                                values[761] = Some(TermAction::Reduce(33));
                                values[762] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[763] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[766] = Some(TermAction::Reduce(33));
                                values[767] = Some(TermAction::Reduce(33));
                                values[769] = Some(TermAction::Reduce(33));
                                values[776] = Some(TermAction::Reduce(33));
                                values[780] = Some(TermAction::Reduce(33));
                                values[782] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[783] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[788] = Some(TermAction::Reduce(97));
                                values[789] = Some(TermAction::Reduce(97));
                                values[791] = Some(TermAction::Reduce(97));
                                values[793] = Some(TermAction::Reduce(97));
                                values[796] = Some(TermAction::Reduce(97));
                                values[797] = Some(TermAction::Reduce(97));
                                values[802] = Some(TermAction::Reduce(97));
                                values[803] = Some(TermAction::Reduce(51));
                                values[809] = Some(TermAction::Reduce(97));
                                values[811] = Some(TermAction::Reduce(97));
                                values[828] = Some(TermAction::Reduce(48));
                                values[837] = Some(TermAction::Reduce(48));
                                values[856] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[857] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[859] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[861] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[864] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[865] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[870] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[877] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, false)),
                                );
                                values[879] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[896] = Some(
                                    TermAction::Shift(ShiftTarget::new(27, false)),
                                );
                                values[905] = Some(TermAction::Reduce(50));
                                values[918] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[919] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[924] = Some(TermAction::Reduce(97));
                                values[925] = Some(TermAction::Reduce(97));
                                values[927] = Some(TermAction::Reduce(97));
                                values[929] = Some(TermAction::Reduce(97));
                                values[932] = Some(TermAction::Reduce(97));
                                values[933] = Some(TermAction::Reduce(97));
                                values[938] = Some(TermAction::Reduce(97));
                                values[945] = Some(TermAction::Reduce(97));
                                values[947] = Some(TermAction::Reduce(97));
                                values[964] = Some(TermAction::Reduce(49));
                                values[973] = Some(TermAction::Reduce(49));
                                values[1007] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[1020] = Some(TermAction::Reduce(14));
                                values[1021] = Some(TermAction::Reduce(14));
                                values[1032] = Some(TermAction::Reduce(14));
                                values[1041] = Some(TermAction::Reduce(14));
                                values[1048] = Some(TermAction::Reduce(14));
                                values[1052] = Some(TermAction::Reduce(14));
                                values[1054] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, false)),
                                );
                                values[1055] = Some(
                                    TermAction::Shift(ShiftTarget::new(33, false)),
                                );
                                values[1082] = Some(TermAction::Reduce(97));
                                values[1083] = Some(TermAction::Reduce(97));
                                values[1085] = Some(
                                    TermAction::Shift(ShiftTarget::new(34, true)),
                                );
                                values[1088] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, false)),
                                );
                                values[1089] = Some(
                                    TermAction::Shift(ShiftTarget::new(33, false)),
                                );
                                values[1116] = Some(TermAction::Reduce(97));
                                values[1117] = Some(TermAction::Reduce(97));
                                values[1122] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, false)),
                                );
                                values[1123] = Some(
                                    TermAction::Shift(ShiftTarget::new(33, false)),
                                );
                                values[1150] = Some(TermAction::Reduce(97));
                                values[1151] = Some(TermAction::Reduce(97));
                                values[1184] = Some(
                                    TermAction::Shift(ShiftTarget::new(35, false)),
                                );
                                values[1190] = Some(TermAction::Reduce(10));
                                values[1191] = Some(TermAction::Reduce(10));
                                values[1202] = Some(TermAction::Reduce(10));
                                values[1211] = Some(TermAction::Reduce(10));
                                values[1218] = Some(TermAction::Reduce(10));
                                values[1222] = Some(TermAction::Reduce(10));
                                values[1252] = Some(
                                    TermAction::Shift(ShiftTarget::new(37, false)),
                                );
                                values[1258] = Some(TermAction::Reduce(9));
                                values[1259] = Some(TermAction::Reduce(9));
                                values[1270] = Some(TermAction::Reduce(9));
                                values[1279] = Some(TermAction::Reduce(9));
                                values[1286] = Some(TermAction::Reduce(9));
                                values[1290] = Some(TermAction::Reduce(9));
                                values[1304] = Some(
                                    TermAction::Shift(ShiftTarget::new(39, false)),
                                );
                                values[1320] = Some(TermAction::Reduce(11));
                                values[1326] = Some(
                                    TermAction::Shift(ShiftTarget::new(40, false)),
                                );
                                values[1327] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[1355] = Some(TermAction::Reduce(97));
                                values[1360] = Some(
                                    TermAction::Shift(ShiftTarget::new(40, false)),
                                );
                                values[1361] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[1389] = Some(TermAction::Reduce(97));
                                values[1394] = Some(
                                    TermAction::Shift(ShiftTarget::new(40, false)),
                                );
                                values[1395] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[1423] = Some(TermAction::Reduce(97));
                                values[1456] = Some(TermAction::Reduce(12));
                                values[1491] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1497] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1499] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1500] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1501] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1502] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1503] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1504] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1505] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1506] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1507] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1508] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1509] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1510] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1511] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1512] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1513] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1514] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1515] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1516] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1517] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1518] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1519] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1520] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1521] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1522] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1523] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1524] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1525] = Some(TermAction::Reduce(55));
                                values[1526] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1534] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1535] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1536] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1537] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1538] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1539] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1556] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1559] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1560] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1569] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1570] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1578] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1579] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1581] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1582] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1583] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1586] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1587] = Some(
                                    TermAction::Shift(ShiftTarget::new(47, false)),
                                );
                                values[1603] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1604] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1612] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1613] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1615] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1616] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1617] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1620] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1621] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1637] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1638] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1646] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1647] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1649] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1650] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1651] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1654] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1655] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1671] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1672] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1680] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1681] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1683] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1684] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1685] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1688] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1689] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1701] = Some(TermAction::Reduce(27));
                                values[1703] = Some(TermAction::Reduce(27));
                                values[1704] = Some(TermAction::Reduce(27));
                                values[1705] = Some(TermAction::Reduce(27));
                                values[1706] = Some(TermAction::Reduce(27));
                                values[1707] = Some(TermAction::Reduce(27));
                                values[1708] = Some(TermAction::Reduce(27));
                                values[1709] = Some(TermAction::Reduce(27));
                                values[1710] = Some(TermAction::Reduce(27));
                                values[1711] = Some(TermAction::Reduce(27));
                                values[1712] = Some(TermAction::Reduce(27));
                                values[1713] = Some(TermAction::Reduce(27));
                                values[1714] = Some(TermAction::Reduce(27));
                                values[1715] = Some(TermAction::Reduce(27));
                                values[1716] = Some(TermAction::Reduce(27));
                                values[1717] = Some(TermAction::Reduce(27));
                                values[1718] = Some(TermAction::Reduce(27));
                                values[1719] = Some(TermAction::Reduce(27));
                                values[1720] = Some(TermAction::Reduce(27));
                                values[1721] = Some(TermAction::Reduce(27));
                                values[1722] = Some(TermAction::Reduce(27));
                                values[1723] = Some(TermAction::Reduce(27));
                                values[1724] = Some(TermAction::Reduce(27));
                                values[1725] = Some(TermAction::Reduce(27));
                                values[1726] = Some(TermAction::Reduce(27));
                                values[1727] = Some(TermAction::Reduce(27));
                                values[1728] = Some(TermAction::Reduce(27));
                                values[1729] = Some(TermAction::Reduce(27));
                                values[1730] = Some(TermAction::Reduce(27));
                                values[1735] = Some(TermAction::Reduce(17));
                                values[1737] = Some(TermAction::Reduce(17));
                                values[1738] = Some(TermAction::Reduce(17));
                                values[1739] = Some(TermAction::Reduce(17));
                                values[1740] = Some(TermAction::Reduce(17));
                                values[1741] = Some(TermAction::Reduce(17));
                                values[1742] = Some(TermAction::Reduce(17));
                                values[1743] = Some(TermAction::Reduce(17));
                                values[1744] = Some(TermAction::Reduce(17));
                                values[1745] = Some(TermAction::Reduce(17));
                                values[1746] = Some(TermAction::Reduce(17));
                                values[1747] = Some(TermAction::Reduce(17));
                                values[1748] = Some(TermAction::Reduce(17));
                                values[1749] = Some(TermAction::Reduce(17));
                                values[1750] = Some(TermAction::Reduce(17));
                                values[1751] = Some(TermAction::Reduce(17));
                                values[1752] = Some(TermAction::Reduce(17));
                                values[1753] = Some(TermAction::Reduce(17));
                                values[1754] = Some(TermAction::Reduce(17));
                                values[1755] = Some(TermAction::Reduce(17));
                                values[1756] = Some(TermAction::Reduce(17));
                                values[1757] = Some(TermAction::Reduce(17));
                                values[1758] = Some(TermAction::Reduce(17));
                                values[1759] = Some(TermAction::Reduce(17));
                                values[1760] = Some(TermAction::Reduce(17));
                                values[1761] = Some(TermAction::Reduce(17));
                                values[1762] = Some(TermAction::Reduce(17));
                                values[1763] = Some(TermAction::Reduce(17));
                                values[1764] = Some(TermAction::Reduce(17));
                                values[1769] = Some(TermAction::Reduce(52));
                                values[1771] = Some(TermAction::Reduce(52));
                                values[1772] = Some(TermAction::Reduce(52));
                                values[1773] = Some(TermAction::Reduce(52));
                                values[1774] = Some(TermAction::Reduce(52));
                                values[1775] = Some(TermAction::Reduce(52));
                                values[1776] = Some(TermAction::Reduce(52));
                                values[1777] = Some(TermAction::Reduce(52));
                                values[1778] = Some(TermAction::Reduce(52));
                                values[1779] = Some(TermAction::Reduce(52));
                                values[1780] = Some(TermAction::Reduce(52));
                                values[1781] = Some(TermAction::Reduce(52));
                                values[1782] = Some(TermAction::Reduce(52));
                                values[1783] = Some(TermAction::Reduce(52));
                                values[1784] = Some(TermAction::Reduce(52));
                                values[1785] = Some(TermAction::Reduce(52));
                                values[1786] = Some(TermAction::Reduce(52));
                                values[1787] = Some(TermAction::Reduce(52));
                                values[1788] = Some(TermAction::Reduce(52));
                                values[1789] = Some(TermAction::Reduce(52));
                                values[1790] = Some(TermAction::Reduce(52));
                                values[1791] = Some(TermAction::Reduce(52));
                                values[1792] = Some(TermAction::Reduce(52));
                                values[1793] = Some(TermAction::Reduce(52));
                                values[1794] = Some(TermAction::Reduce(52));
                                values[1795] = Some(TermAction::Reduce(52));
                                values[1796] = Some(TermAction::Reduce(52));
                                values[1797] = Some(TermAction::Reduce(52));
                                values[1798] = Some(TermAction::Reduce(52));
                                values[1803] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1805] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1806] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1807] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1808] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1809] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1810] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1811] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1812] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1813] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1814] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1815] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1816] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1817] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1818] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1819] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1820] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1821] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1822] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1823] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1824] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1825] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1826] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1827] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1828] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1829] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1830] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1831] = Some(TermAction::Reduce(54));
                                values[1832] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1837] = Some(TermAction::Reduce(53));
                                values[1839] = Some(TermAction::Reduce(53));
                                values[1840] = Some(TermAction::Reduce(53));
                                values[1841] = Some(TermAction::Reduce(53));
                                values[1842] = Some(TermAction::Reduce(53));
                                values[1843] = Some(TermAction::Reduce(53));
                                values[1844] = Some(TermAction::Reduce(53));
                                values[1845] = Some(TermAction::Reduce(53));
                                values[1846] = Some(TermAction::Reduce(53));
                                values[1847] = Some(TermAction::Reduce(53));
                                values[1848] = Some(TermAction::Reduce(53));
                                values[1849] = Some(TermAction::Reduce(53));
                                values[1850] = Some(TermAction::Reduce(53));
                                values[1851] = Some(TermAction::Reduce(53));
                                values[1852] = Some(TermAction::Reduce(53));
                                values[1853] = Some(TermAction::Reduce(53));
                                values[1854] = Some(TermAction::Reduce(53));
                                values[1855] = Some(TermAction::Reduce(53));
                                values[1856] = Some(TermAction::Reduce(53));
                                values[1857] = Some(TermAction::Reduce(53));
                                values[1858] = Some(TermAction::Reduce(53));
                                values[1859] = Some(TermAction::Reduce(53));
                                values[1860] = Some(TermAction::Reduce(53));
                                values[1861] = Some(TermAction::Reduce(53));
                                values[1862] = Some(TermAction::Reduce(53));
                                values[1863] = Some(TermAction::Reduce(53));
                                values[1864] = Some(TermAction::Reduce(53));
                                values[1865] = Some(TermAction::Reduce(53));
                                values[1866] = Some(TermAction::Reduce(53));
                                values[1899] = Some(
                                    TermAction::Shift(ShiftTarget::new(56, false)),
                                );
                                values[1904] = Some(TermAction::Reduce(16));
                                values[1905] = Some(TermAction::Reduce(16));
                                values[1916] = Some(TermAction::Reduce(16));
                                values[1920] = Some(TermAction::Reduce(16));
                                values[1925] = Some(TermAction::Reduce(16));
                                values[1932] = Some(TermAction::Reduce(16));
                                values[1936] = Some(TermAction::Reduce(16));
                                values[1938] = Some(
                                    TermAction::Shift(ShiftTarget::new(58, false)),
                                );
                                values[1939] = Some(
                                    TermAction::Shift(ShiftTarget::new(59, false)),
                                );
                                values[1954] = Some(TermAction::Reduce(97));
                                values[1972] = Some(
                                    TermAction::Shift(ShiftTarget::new(58, false)),
                                );
                                values[1973] = Some(
                                    TermAction::Shift(ShiftTarget::new(59, false)),
                                );
                                values[1988] = Some(TermAction::Reduce(97));
                                values[2006] = Some(
                                    TermAction::Shift(ShiftTarget::new(58, false)),
                                );
                                values[2007] = Some(
                                    TermAction::Shift(ShiftTarget::new(59, false)),
                                );
                                values[2022] = Some(TermAction::Reduce(97));
                                values[2056] = Some(
                                    TermAction::Shift(ShiftTarget::new(61, false)),
                                );
                                values[2074] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[2075] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[2080] = Some(TermAction::Reduce(97));
                                values[2081] = Some(TermAction::Reduce(97));
                                values[2083] = Some(TermAction::Reduce(97));
                                values[2085] = Some(TermAction::Reduce(97));
                                values[2088] = Some(TermAction::Reduce(97));
                                values[2089] = Some(TermAction::Reduce(97));
                                values[2094] = Some(TermAction::Reduce(97));
                                values[2101] = Some(TermAction::Reduce(97));
                                values[2103] = Some(TermAction::Reduce(97));
                                values[2120] = Some(TermAction::Reduce(13));
                                values[2136] = Some(TermAction::Reduce(13));
                                values[2148] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2149] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[2151] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[2153] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[2156] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[2157] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[2162] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[2169] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, false)),
                                );
                                values[2171] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[2204] = Some(
                                    TermAction::Shift(ShiftTarget::new(65, false)),
                                );
                                values[2205] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[2210] = Some(TermAction::Reduce(8));
                                values[2211] = Some(TermAction::Reduce(8));
                                values[2222] = Some(TermAction::Reduce(8));
                                values[2231] = Some(TermAction::Reduce(8));
                                values[2238] = Some(TermAction::Reduce(8));
                                values[2242] = Some(TermAction::Reduce(8));
                                values[2244] = Some(
                                    TermAction::Shift(ShiftTarget::new(67, false)),
                                );
                                values[2245] = Some(
                                    TermAction::Shift(ShiftTarget::new(68, false)),
                                );
                                values[2256] = Some(TermAction::Reduce(97));
                                values[2272] = Some(TermAction::Reduce(97));
                                values[2278] = Some(
                                    TermAction::Shift(ShiftTarget::new(67, false)),
                                );
                                values[2279] = Some(
                                    TermAction::Shift(ShiftTarget::new(68, false)),
                                );
                                values[2290] = Some(TermAction::Reduce(97));
                                values[2306] = Some(TermAction::Reduce(97));
                                values[2312] = Some(
                                    TermAction::Shift(ShiftTarget::new(67, false)),
                                );
                                values[2313] = Some(
                                    TermAction::Shift(ShiftTarget::new(68, false)),
                                );
                                values[2324] = Some(TermAction::Reduce(97));
                                values[2340] = Some(TermAction::Reduce(97));
                                values[2358] = Some(TermAction::Reduce(15));
                                values[2367] = Some(TermAction::Reduce(15));
                                values[2374] = Some(TermAction::Reduce(15));
                                values[2378] = Some(TermAction::Reduce(15));
                                values[2380] = Some(TermAction::Reduce(96));
                                values[2381] = Some(TermAction::Reduce(96));
                                values[2392] = Some(TermAction::Reduce(96));
                                values[2393] = Some(
                                    TermAction::Shift(ShiftTarget::new(71, false)),
                                );
                                values[2398] = Some(TermAction::Reduce(96));
                                values[2399] = Some(TermAction::Reduce(96));
                                values[2401] = Some(TermAction::Reduce(96));
                                values[2408] = Some(TermAction::Reduce(96));
                                values[2412] = Some(TermAction::Reduce(96));
                                values[2428] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2429] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2448] = Some(TermAction::Reduce(94));
                                values[2449] = Some(TermAction::Reduce(94));
                                values[2460] = Some(TermAction::Reduce(94));
                                values[2462] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2463] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2466] = Some(TermAction::Reduce(94));
                                values[2467] = Some(TermAction::Reduce(94));
                                values[2469] = Some(TermAction::Reduce(94));
                                values[2476] = Some(TermAction::Reduce(94));
                                values[2480] = Some(TermAction::Reduce(94));
                                values[2482] = Some(TermAction::Reduce(97));
                                values[2483] = Some(TermAction::Reduce(97));
                                values[2494] = Some(TermAction::Reduce(97));
                                values[2500] = Some(
                                    TermAction::Shift(ShiftTarget::new(74, false)),
                                );
                                values[2501] = Some(
                                    TermAction::Shift(ShiftTarget::new(77, false)),
                                );
                                values[2503] = Some(TermAction::Reduce(97));
                                values[2510] = Some(TermAction::Reduce(97));
                                values[2514] = Some(TermAction::Reduce(97));
                                values[2526] = Some(
                                    TermAction::Shift(ShiftTarget::new(75, false)),
                                );
                                values[2527] = Some(
                                    TermAction::Shift(ShiftTarget::new(75, false)),
                                );
                                values[2530] = Some(TermAction::Reduce(97));
                                values[2531] = Some(TermAction::Reduce(97));
                                values[2564] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2565] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2584] = Some(TermAction::Reduce(37));
                                values[2585] = Some(TermAction::Reduce(37));
                                values[2596] = Some(TermAction::Reduce(37));
                                values[2598] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2599] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2605] = Some(TermAction::Reduce(37));
                                values[2612] = Some(TermAction::Reduce(37));
                                values[2616] = Some(TermAction::Reduce(37));
                                values[2628] = Some(
                                    TermAction::Shift(ShiftTarget::new(78, false)),
                                );
                                values[2629] = Some(
                                    TermAction::Shift(ShiftTarget::new(78, false)),
                                );
                                values[2632] = Some(TermAction::Reduce(97));
                                values[2633] = Some(TermAction::Reduce(97));
                                values[2666] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2667] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2686] = Some(TermAction::Reduce(38));
                                values[2687] = Some(TermAction::Reduce(38));
                                values[2698] = Some(TermAction::Reduce(38));
                                values[2700] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2701] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2707] = Some(TermAction::Reduce(38));
                                values[2714] = Some(TermAction::Reduce(38));
                                values[2718] = Some(TermAction::Reduce(38));
                                values[2720] = Some(TermAction::Reduce(31));
                                values[2721] = Some(TermAction::Reduce(31));
                                values[2732] = Some(TermAction::Reduce(31));
                                values[2741] = Some(TermAction::Reduce(31));
                                values[2748] = Some(TermAction::Reduce(31));
                                values[2752] = Some(TermAction::Reduce(31));
                                values[2754] = Some(
                                    TermAction::Shift(ShiftTarget::new(82, false)),
                                );
                                values[2755] = Some(
                                    TermAction::Shift(ShiftTarget::new(83, false)),
                                );
                                values[2766] = Some(TermAction::Reduce(97));
                                values[2775] = Some(TermAction::Reduce(97));
                                values[2788] = Some(
                                    TermAction::Shift(ShiftTarget::new(82, false)),
                                );
                                values[2789] = Some(
                                    TermAction::Shift(ShiftTarget::new(83, false)),
                                );
                                values[2800] = Some(TermAction::Reduce(97));
                                values[2809] = Some(TermAction::Reduce(97));
                                values[2822] = Some(
                                    TermAction::Shift(ShiftTarget::new(82, false)),
                                );
                                values[2823] = Some(
                                    TermAction::Shift(ShiftTarget::new(83, false)),
                                );
                                values[2834] = Some(TermAction::Reduce(97));
                                values[2843] = Some(TermAction::Reduce(97));
                                values[2856] = Some(
                                    TermAction::Shift(ShiftTarget::new(85, false)),
                                );
                                values[2857] = Some(
                                    TermAction::Shift(ShiftTarget::new(86, false)),
                                );
                                values[2888] = Some(TermAction::Reduce(97));
                                values[2890] = Some(
                                    TermAction::Shift(ShiftTarget::new(85, false)),
                                );
                                values[2891] = Some(
                                    TermAction::Shift(ShiftTarget::new(86, false)),
                                );
                                values[2922] = Some(TermAction::Reduce(97));
                                values[2924] = Some(
                                    TermAction::Shift(ShiftTarget::new(85, false)),
                                );
                                values[2925] = Some(
                                    TermAction::Shift(ShiftTarget::new(86, false)),
                                );
                                values[2956] = Some(TermAction::Reduce(97));
                                values
                            },
                            spans: &[],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 2784usize];
                                values[32] = Some(ShiftTarget::new(6, true));
                                values[38] = Some(ShiftTarget::new(6, false));
                                values[47] = Some(ShiftTarget::new(8, true));
                                values[62] = Some(ShiftTarget::new(8, false));
                                values[79] = Some(ShiftTarget::new(5, true));
                                values[94] = Some(ShiftTarget::new(5, false));
                                values[111] = Some(ShiftTarget::new(4, true));
                                values[126] = Some(ShiftTarget::new(4, false));
                                values[257] = Some(ShiftTarget::new(84, true));
                                values[258] = Some(ShiftTarget::new(84, false));
                                values[261] = Some(ShiftTarget::new(84, false));
                                values[263] = Some(ShiftTarget::new(84, false));
                                values[267] = Some(ShiftTarget::new(84, false));
                                values[268] = Some(ShiftTarget::new(70, true));
                                values[272] = Some(ShiftTarget::new(84, false));
                                values[273] = Some(ShiftTarget::new(84, false));
                                values[274] = Some(ShiftTarget::new(84, false));
                                values[283] = Some(ShiftTarget::new(70, false));
                                values[507] = Some(ShiftTarget::new(20, true));
                                values[538] = Some(ShiftTarget::new(17, true));
                                values[539] = Some(ShiftTarget::new(19, true));
                                values[571] = Some(ShiftTarget::new(18, true));
                                values[698] = Some(ShiftTarget::new(22, true));
                                values[699] = Some(ShiftTarget::new(19, true));
                                values[731] = Some(ShiftTarget::new(18, true));
                                values[742] = Some(ShiftTarget::new(24, true));
                                values[751] = Some(ShiftTarget::new(25, true));
                                values[755] = Some(ShiftTarget::new(26, true));
                                values[756] = Some(ShiftTarget::new(29, true));
                                values[766] = Some(ShiftTarget::new(25, false));
                                values[801] = Some(ShiftTarget::new(81, true));
                                values[802] = Some(ShiftTarget::new(81, false));
                                values[805] = Some(ShiftTarget::new(81, false));
                                values[807] = Some(ShiftTarget::new(81, false));
                                values[811] = Some(ShiftTarget::new(81, false));
                                values[812] = Some(ShiftTarget::new(70, true));
                                values[816] = Some(ShiftTarget::new(81, false));
                                values[817] = Some(ShiftTarget::new(81, false));
                                values[818] = Some(ShiftTarget::new(81, false));
                                values[827] = Some(ShiftTarget::new(70, false));
                                values[870] = Some(ShiftTarget::new(28, true));
                                values[879] = Some(ShiftTarget::new(25, true));
                                values[894] = Some(ShiftTarget::new(25, false));
                                values[995] = Some(ShiftTarget::new(36, true));
                                values[996] = Some(ShiftTarget::new(38, true));
                                values[1007] = Some(ShiftTarget::new(64, true));
                                values[1022] = Some(ShiftTarget::new(64, false));
                                values[1039] = Some(ShiftTarget::new(5, true));
                                values[1054] = Some(ShiftTarget::new(5, false));
                                values[1071] = Some(ShiftTarget::new(4, true));
                                values[1086] = Some(ShiftTarget::new(4, false));
                                values[1251] = Some(ShiftTarget::new(42, true));
                                values[1252] = Some(ShiftTarget::new(38, true));
                                values[1263] = Some(ShiftTarget::new(43, true));
                                values[1278] = Some(ShiftTarget::new(43, false));
                                values[1295] = Some(ShiftTarget::new(5, true));
                                values[1310] = Some(ShiftTarget::new(5, false));
                                values[1327] = Some(ShiftTarget::new(4, true));
                                values[1342] = Some(ShiftTarget::new(4, false));
                                values[1383] = Some(ShiftTarget::new(57, true));
                                values[1416] = Some(ShiftTarget::new(52, true));
                                values[1429] = Some(ShiftTarget::new(53, true));
                                values[1430] = Some(ShiftTarget::new(55, true));
                                values[1431] = Some(ShiftTarget::new(52, false));
                                values[1449] = Some(ShiftTarget::new(51, true));
                                values[1482] = Some(ShiftTarget::new(47, true));
                                values[1496] = Some(ShiftTarget::new(47, false));
                                values[1497] = Some(ShiftTarget::new(47, false));
                                values[1499] = Some(ShiftTarget::new(47, false));
                                values[1514] = Some(ShiftTarget::new(48, true));
                                values[1528] = Some(ShiftTarget::new(48, false));
                                values[1529] = Some(ShiftTarget::new(48, false));
                                values[1531] = Some(ShiftTarget::new(48, false));
                                values[1546] = Some(ShiftTarget::new(49, true));
                                values[1560] = Some(ShiftTarget::new(49, false));
                                values[1561] = Some(ShiftTarget::new(49, false));
                                values[1563] = Some(ShiftTarget::new(49, false));
                                values[1578] = Some(ShiftTarget::new(50, true));
                                values[1592] = Some(ShiftTarget::new(50, false));
                                values[1593] = Some(ShiftTarget::new(50, false));
                                values[1595] = Some(ShiftTarget::new(50, false));
                                values[1704] = Some(ShiftTarget::new(54, true));
                                values[1719] = Some(ShiftTarget::new(54, false));
                                values[1839] = Some(ShiftTarget::new(60, true));
                                values[1854] = Some(ShiftTarget::new(60, false));
                                values[1871] = Some(ShiftTarget::new(5, true));
                                values[1886] = Some(ShiftTarget::new(5, false));
                                values[1903] = Some(ShiftTarget::new(4, true));
                                values[1918] = Some(ShiftTarget::new(4, false));
                                values[1958] = Some(ShiftTarget::new(62, true));
                                values[1967] = Some(ShiftTarget::new(63, true));
                                values[1982] = Some(ShiftTarget::new(63, false));
                                values[2017] = Some(ShiftTarget::new(66, true));
                                values[2018] = Some(ShiftTarget::new(66, false));
                                values[2021] = Some(ShiftTarget::new(66, false));
                                values[2023] = Some(ShiftTarget::new(66, false));
                                values[2027] = Some(ShiftTarget::new(66, false));
                                values[2028] = Some(ShiftTarget::new(70, true));
                                values[2032] = Some(ShiftTarget::new(66, false));
                                values[2033] = Some(ShiftTarget::new(66, false));
                                values[2034] = Some(ShiftTarget::new(66, false));
                                values[2043] = Some(ShiftTarget::new(70, false));
                                values[2055] = Some(ShiftTarget::new(57, true));
                                values[2127] = Some(ShiftTarget::new(69, true));
                                values[2142] = Some(ShiftTarget::new(69, false));
                                values[2159] = Some(ShiftTarget::new(5, true));
                                values[2174] = Some(ShiftTarget::new(5, false));
                                values[2191] = Some(ShiftTarget::new(4, true));
                                values[2206] = Some(ShiftTarget::new(4, false));
                                values[2268] = Some(ShiftTarget::new(73, false));
                                values[2269] = Some(ShiftTarget::new(73, true));
                                values[2298] = Some(ShiftTarget::new(72, true));
                                values[2299] = Some(ShiftTarget::new(19, true));
                                values[2331] = Some(ShiftTarget::new(18, true));
                                values[2349] = Some(ShiftTarget::new(80, true));
                                values[2366] = Some(ShiftTarget::new(80, false));
                                values[2382] = Some(ShiftTarget::new(75, true));
                                values[2398] = Some(ShiftTarget::new(75, false));
                                values[2426] = Some(ShiftTarget::new(76, true));
                                values[2427] = Some(ShiftTarget::new(19, true));
                                values[2459] = Some(ShiftTarget::new(18, true));
                                values[2478] = Some(ShiftTarget::new(78, true));
                                values[2494] = Some(ShiftTarget::new(78, false));
                                values[2522] = Some(ShiftTarget::new(79, true));
                                values[2523] = Some(ShiftTarget::new(19, true));
                                values[2555] = Some(ShiftTarget::new(18, true));
                                values[2607] = Some(ShiftTarget::new(69, true));
                                values[2622] = Some(ShiftTarget::new(69, false));
                                values[2639] = Some(ShiftTarget::new(5, true));
                                values[2654] = Some(ShiftTarget::new(5, false));
                                values[2671] = Some(ShiftTarget::new(4, true));
                                values[2686] = Some(ShiftTarget::new(4, false));
                                values[2703] = Some(ShiftTarget::new(69, true));
                                values[2718] = Some(ShiftTarget::new(69, false));
                                values[2735] = Some(ShiftTarget::new(5, true));
                                values[2750] = Some(ShiftTarget::new(5, false));
                                values[2767] = Some(ShiftTarget::new(4, true));
                                values[2782] = Some(ShiftTarget::new(4, false));
                                values
                            },
                            spans: &[],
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
        