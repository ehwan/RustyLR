
// ================================User Codes Begin================================
type Diagnostics = Vec<std::ops::Range<usize>>;

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 31
# of states: 98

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
14: Array -> '[' WS ']'
15: Array -> '[' Elements ']'
16: Elements -> $sep(Element, ',', +)
17: Element -> WS Value WS
18: String -> '"' Character* '"'
19: Character -> '\\' Escape
20: Character -> [' '-'\u{10ffff}']-'"'-'\\'
21: Escape -> '"'
22: Escape -> '\\'
23: Escape -> '/'
24: Escape -> 'b'
25: Escape -> 'f'
26: Escape -> 'n'
27: Escape -> 'r'
28: Escape -> 't'
29: Escape -> 'u' Hex Hex Hex Hex
30: Hex -> ['0'-'9']
31: Hex -> ['A'-'F']
32: Hex -> ['a'-'f']
33: Number -> Integer ('.', Digits)? Exponent
34: Integer -> ['0'-'9']
35: Integer -> Onenine Digit+
36: Integer -> '-' ['0'-'9']
37: Integer -> '-' Onenine Digit+
38: Onenine -> ['1'-'9']
39: Exponent -> ""
40: Exponent -> 'E' Sign Digit+
41: Exponent -> 'e' Sign Digit+
42: Sign -> ""
43: Sign -> '+'
44: Sign -> '-'
45: WS -> ""
46: WS -> ' ' WS
47: WS -> ['\t', '\n', '\r'] WS
48: "true" -> 't' 'r' 'u' 'e'
49: "false" -> 'f' 'a' 'l' 's' 'e'
50: "null" -> 'n' 'u' 'l' 'l'
51: $sep(Element, ',', +) -> Element
52: $sep(Element, ',', +) -> $sep(Element, ',', +) ',' Element
53: $sep(Element, ',', +) -> $sep(Element, ',', +)
54: Character+ -> Character
55: Character+ -> Character+ Character
56: Character* -> Character+
57: Character* ->
58: [' '-'\u{10ffff}']-'"'-'\\' -> ' '
59: [' '-'\u{10ffff}']-'"'-'\\' -> ['!', '#'-'*', ..., '~'-'\u{10ffff}']
60: [' '-'\u{10ffff}']-'"'-'\\' -> '+'
61: [' '-'\u{10ffff}']-'"'-'\\' -> ','
62: [' '-'\u{10ffff}']-'"'-'\\' -> '-'
63: [' '-'\u{10ffff}']-'"'-'\\' -> '.'
64: [' '-'\u{10ffff}']-'"'-'\\' -> '/'
65: [' '-'\u{10ffff}']-'"'-'\\' -> '0'
66: [' '-'\u{10ffff}']-'"'-'\\' -> ['1'-'9']
67: [' '-'\u{10ffff}']-'"'-'\\' -> ':'
68: [' '-'\u{10ffff}']-'"'-'\\' -> ['A'-'D', 'F']
69: [' '-'\u{10ffff}']-'"'-'\\' -> 'E'
70: [' '-'\u{10ffff}']-'"'-'\\' -> '['
71: [' '-'\u{10ffff}']-'"'-'\\' -> ']'
72: [' '-'\u{10ffff}']-'"'-'\\' -> 'a'
73: [' '-'\u{10ffff}']-'"'-'\\' -> 'b'
74: [' '-'\u{10ffff}']-'"'-'\\' -> ['c'-'d']
75: [' '-'\u{10ffff}']-'"'-'\\' -> 'e'
76: [' '-'\u{10ffff}']-'"'-'\\' -> 'f'
77: [' '-'\u{10ffff}']-'"'-'\\' -> 'l'
78: [' '-'\u{10ffff}']-'"'-'\\' -> 'n'
79: [' '-'\u{10ffff}']-'"'-'\\' -> 'r'
80: [' '-'\u{10ffff}']-'"'-'\\' -> 's'
81: [' '-'\u{10ffff}']-'"'-'\\' -> 't'
82: [' '-'\u{10ffff}']-'"'-'\\' -> 'u'
83: [' '-'\u{10ffff}']-'"'-'\\' -> '{'
84: [' '-'\u{10ffff}']-'"'-'\\' -> '}'
85: ['A'-'F'] -> ['A'-'D', 'F']
86: ['A'-'F'] -> 'E'
87: ['a'-'f'] -> 'a'
88: ['a'-'f'] -> 'b'
89: ['a'-'f'] -> ['c'-'d']
90: ['a'-'f'] -> 'e'
91: ['a'-'f'] -> 'f'
92: Digit+ -> ['0'-'9']
93: Digit+ -> Digit+ ['0'-'9']
94: ['0'-'9'] -> '0'
95: ['0'-'9'] -> ['1'-'9']
96: ('.', Digits) -> '.' Digit+
97: ('.', Digits)? -> ('.', Digits)
98: ('.', Digits)? ->
99: "" ->
100: Augmented -> VirtualStart(0) Json eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
/**Parse `Json` from an iterator of `char` tokens or a `&str`.

`JsonContext::new().parse(input)` returns the first successful value or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `Diagnostics`
- **Location** `std::ops::Range<usize>`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. `default()` is equivalent. `new_in(allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
#[allow(non_camel_case_types, dead_code)]
pub type JsonContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = JsonDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
///Depth-first context for [`JsonContext`]. The allocator can be a borrowed handle.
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
/// A parsing failure, either `Failure::Syntax` with [`SyntaxError`] diagnostics or `Failure::Allocation`.
///
/// Use `kind()` to classify the failure and `as_syntax()` to borrow the diagnostics.
/// `input_index()` gives the zero-based token index. For allocation failures and
/// invalid contexts, `input_index()`, `location()` and `term()` all return `None`.
///
/// Check each `parse_all` item for a late allocation failure.
/// Call `reset()` before reusing the context.
pub type ParseError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::Failure<
    SyntaxError<__RustyLRAllocator>,
>;
#[allow(unused_imports)]
use ::rusty_lr::parser::allocation::PushValue as _;
#[allow(dead_code)]
/**Diagnostics carried by `Failure::Syntax` in [`ParseError`].

At a failing position, `term()` identifies the `char` token or EOF. `location()` borrows the location of type `std::ops::Range<usize>`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr::DefaultReduceActionError`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    char,
    std::ops::Range<usize>,
    ::rusty_lr::DefaultReduceActionError,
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
    Elements,
    Element,
    String,
    Character,
    Escape,
    Hex,
    Number,
    Integer,
    Onenine,
    Exponent,
    Sign,
    WS,
    _LiteralString22,
    _LiteralString23,
    _LiteralString24,
    _ElementSepPlusInner25,
    _ElementSepPlus26,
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
        assert!(value < 34usize, "Non-terminal index out of bounds");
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
            NonTerminals::Elements => "Elements",
            NonTerminals::Element => "Element",
            NonTerminals::String => "String",
            NonTerminals::Character => "Character",
            NonTerminals::Escape => "Escape",
            NonTerminals::Hex => "Hex",
            NonTerminals::Number => "Number",
            NonTerminals::Integer => "Integer",
            NonTerminals::Onenine => "Onenine",
            NonTerminals::Exponent => "Exponent",
            NonTerminals::Sign => "Sign",
            NonTerminals::WS => "WS",
            NonTerminals::_LiteralString22 => "\"true\"",
            NonTerminals::_LiteralString23 => "\"false\"",
            NonTerminals::_LiteralString24 => "\"null\"",
            NonTerminals::_ElementSepPlusInner25 => "$sep(Element, ',', +)",
            NonTerminals::_ElementSepPlus26 => "$sep(Element, ',', +)",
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
            NonTerminals::Elements => None,
            NonTerminals::Element => None,
            NonTerminals::String => None,
            NonTerminals::Character => None,
            NonTerminals::Escape => None,
            NonTerminals::Hex => None,
            NonTerminals::Number => None,
            NonTerminals::Integer => None,
            NonTerminals::Onenine => None,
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
            NonTerminals::_ElementSepPlusInner25 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ElementSepPlus26 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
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
pub enum __RustyLRData<__RustyLRAllocator, __RustyLRData0, __RustyLRData1> {
    __Allocator(
        ::core::convert::Infallible,
        ::core::marker::PhantomData<__RustyLRAllocator>,
    ),
    __variant0(__RustyLRData0),
    __variant1(__RustyLRData1),
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<
    __RustyLRAllocator,
    Diagnostics,
    Vec<Diagnostics, __RustyLRAllocator>,
>;
pub type Data = __Data<::rusty_lr::__prelude::Global>;
impl<__RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy> ::core::fmt::Debug
for __Data<__RustyLRAllocator> {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        match self {
            Self::__Allocator(never, _) => match *never {}
            Self::__variant0(..) => f.write_str(stringify!(__variant0)),
            Self::__variant1(..) => f.write_str(stringify!(__variant1)),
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
    type StartType = Diagnostics;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: __Data<__RustyLRAllocator>) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            __Data::<__RustyLRAllocator>::__variant0(val) => Some(val),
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
    fn __take__variant0<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Diagnostics {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant0(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant1<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<Diagnostics, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant1(value) = slot else { unreachable!() };
        value
    }
    ///Value -> String
    #[inline]
    fn reduce_Value_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<Diagnostics, ::rusty_lr::DefaultReduceActionError> {
            Ok({ vec![] })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Value -> Number
    #[inline]
    fn reduce_Value_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<Diagnostics, ::rusty_lr::DefaultReduceActionError> {
            Ok({ vec![] })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Value -> "true"
    #[inline]
    fn reduce_Value_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<Diagnostics, ::rusty_lr::DefaultReduceActionError> {
            Ok({ vec![] })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Value -> "false"
    #[inline]
    fn reduce_Value_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<Diagnostics, ::rusty_lr::DefaultReduceActionError> {
            Ok({ vec![] })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Value -> "null"
    #[inline]
    fn reduce_Value_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<Diagnostics, ::rusty_lr::DefaultReduceActionError> {
            Ok({ vec![] })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Object -> '{' WS '}'
    #[inline]
    fn reduce_Object_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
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
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Diagnostics, ::rusty_lr::DefaultReduceActionError> {
            Ok({ vec![] })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Object -> '{' Members '}'
    #[inline]
    fn reduce_Object_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant0(_)))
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
        let mut Members = Self::__take__variant0::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = Members;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Object -> '{' error '}'
    #[inline]
    fn reduce_Object_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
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
            > as ::rusty_lr::Location>::empty_after(::core::option::Option::None)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Diagnostics, ::rusty_lr::DefaultReduceActionError> {
            Ok({ vec![__rustylr_location_error] })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Members -> Member ',' Members
    #[inline]
    fn reduce_Members_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant0(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant0(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut Members = Self::__take__variant0::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut Member = Self::__take__variant0::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Diagnostics, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                Member.extend(Members);
                Member
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Member -> WS String WS ':' Element
    #[inline]
    fn reduce_Member_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant0(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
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
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut Element = Self::__take__variant0::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 3);
        debug_assert!(__push_data);
        let __res = Element;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Array -> '[' WS ']'
    #[inline]
    fn reduce_Array_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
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
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Diagnostics, ::rusty_lr::DefaultReduceActionError> {
            Ok({ vec![] })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Array -> '[' Elements ']'
    #[inline]
    fn reduce_Array_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant0(_)))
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
        let mut Elements = Self::__take__variant0::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = Elements;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Elements -> $sep(Element, ',', +)
    #[inline]
    fn reduce_Elements_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut items = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Diagnostics, ::rusty_lr::DefaultReduceActionError> {
            Ok({ items.into_iter().flatten().collect() })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///Element -> WS Value WS
    #[inline]
    fn reduce_Element_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant0(_)))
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
        let mut Value = Self::__take__variant0::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = Value;
        *__data_stack.last_mut().unwrap() = Self::__variant0(__res);
        Ok(())
    }
    ///$sep(Element, ',', +) -> Element
    #[inline]
    fn reduce__ElementSepPlusInner25_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant0(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut __token0 = Self::__take__variant0::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///$sep(Element, ',', +) -> $sep(Element, ',', +) ',' Element
    #[inline]
    fn reduce__ElementSepPlusInner25_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant0(_)))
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
        let mut __token1 = Self::__take__variant0::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => __rustylr_items.push_value(__token1)?,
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
                Self::__variant0(__value) => {
                    Self::__variant0(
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
                Self::Empty => Self::Empty,
                Self::__Allocator(never, _) => match *never {}
            },
        )
    }
    type Term = char;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type Location = std::ops::Range<usize>;
    const ELIDE_NOOP_LOCATION_STACK: bool = <std::ops::Range<
        usize,
    > as ::rusty_lr::Location>::IS_NOOP;
    const MOVE_UNIT_LOCATION: bool = true;
    const HAS_SHARED_REDUCTIONS: bool = false;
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
        location0: &Self::Location,
    ) -> Result<(), ::rusty_lr::parser::Failure<Self::ReduceActionError>> {
        match rule_index {
            3usize => {
                Self::reduce_Value_2(data_stack, location_stack, push_data, location0)
            }
            4usize => {
                Self::reduce_Value_3(data_stack, location_stack, push_data, location0)
            }
            5usize => {
                Self::reduce_Value_4(data_stack, location_stack, push_data, location0)
            }
            6usize => {
                Self::reduce_Value_5(data_stack, location_stack, push_data, location0)
            }
            7usize => {
                Self::reduce_Value_6(data_stack, location_stack, push_data, location0)
            }
            8usize => {
                Self::reduce_Object_0(data_stack, location_stack, push_data, location0)
            }
            9usize => {
                Self::reduce_Object_1(data_stack, location_stack, push_data, location0)
            }
            10usize => {
                Self::reduce_Object_2(data_stack, location_stack, push_data, location0)
            }
            12usize => {
                Self::reduce_Members_1(data_stack, location_stack, push_data, location0)
            }
            13usize => {
                Self::reduce_Member_0(data_stack, location_stack, push_data, location0)
            }
            14usize => {
                Self::reduce_Array_0(data_stack, location_stack, push_data, location0)
            }
            15usize => {
                Self::reduce_Array_1(data_stack, location_stack, push_data, location0)
            }
            16usize => {
                Self::reduce_Elements_0(data_stack, location_stack, push_data, location0)
            }
            17usize => {
                Self::reduce_Element_0(data_stack, location_stack, push_data, location0)
            }
            51usize => {
                Self::reduce__ElementSepPlusInner25_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce__ElementSepPlusInner25_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            11usize | 53usize => {
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            57usize | 98usize | 99usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            38usize | 54usize | 56usize | 92usize | 95usize => {
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            19usize | 35usize | 36usize | 46usize | 47usize | 55usize | 93usize
            | 96usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                let new_len = data_stack.len() - 2usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            18usize | 33usize | 37usize | 40usize | 41usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 3usize);
                }
                let new_len = data_stack.len() - 3usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            48usize | 50usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 4usize);
                }
                let new_len = data_stack.len() - 4usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            29usize | 49usize => {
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
            51usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777267u32),
            52usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620020u32),
            54usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108918u32),
            55usize => ::rusty_lr::parser::table::FoldAction::from_packed(50331703u32),
            92usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108956u32),
            93usize => ::rusty_lr::parser::table::FoldAction::from_packed(50331741u32),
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
            51usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant0(val) => val,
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
            52usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant0(val) => val,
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
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
        Ok(())
    }
}
::rusty_lr::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (Diagnostics, "Diagnostics", false, &
    ["Array", "Element", "Elements", "Json", "Member", "Members", "Object", "Value"]),
    (Vec < Diagnostics, __RustyLRAllocator >, "Vec<Diagnostics, $allocator>", false, &
    ["$sep(Element, ',', +)"])
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr::parser::table::FlatActions<u8, u8, 34usize, 34usize, false>,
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
            0, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 3, 3, 4, 5, 5, 6, 7, 8, 9, 9, 10, 10, 10,
            10, 10, 10, 10, 10, 10, 11, 11, 11, 12, 13, 13, 13, 13, 14, 15, 15, 15, 16,
            16, 16, 17, 17, 17, 18, 19, 20, 21, 21, 22, 23, 23, 24, 24, 25, 25, 25, 25,
            25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25,
            25, 25, 25, 25, 26, 26, 27, 27, 27, 27, 27, 28, 28, 29, 29, 30, 31, 31, 32,
            33,
        ],
        rule_lengths: &[
            1, 1, 1, 1, 1, 1, 1, 1, 3, 3, 3, 1, 3, 5, 3, 3, 1, 3, 3, 2, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 5, 1, 1, 1, 3, 1, 2, 2, 3, 1, 1, 3, 3, 1, 1, 1, 1, 2, 2, 4, 5, 4, 1,
            3, 1, 1, 2, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 2, 1, 0, 0, 3,
        ],
        shift_term_data: &[
            2147516449, 65536, 98305, 65536, 98305, 65536, 98305, 2147713056, 294918,
            360455, 425993, 491531, 2261006, 524303, 720916, 983067, 1409053, 688142,
            524303, 655374, 655375, 622606, 622607, 753664, 786433, 753664, 786433,
            753664, 786433, 851989, 294918, 360455, 425993, 491531, 2261006, 524303,
            720916, 950293, 983067, 1409053, 1015808, 1048577, 2148565023, 1015808,
            1048577, 1015808, 1048577, 1114140, 1179676, 1245196, 1277952, 1310721,
            1277952, 1310721, 1277952, 1310721, 1409053, 1671169, 1671171, 1671172,
            1671173, 1671174, 1671175, 1671176, 1671177, 1671178, 1671179, 1671180,
            1671181, 1671182, 1671183, 1671184, 1671185, 1671186, 1671187, 1671188,
            1671189, 1671190, 1671191, 1671192, 1671193, 1671194, 1671195, 1671196,
            1441822, 1638404, 1638405, 1638406, 1638407, 1638408, 1638409, 1474586,
            1638429, 1638430, 1507333, 1507334, 1507342, 1507343, 1507345, 1507346,
            1507347, 1507350, 1507351, 1540101, 1540102, 1540110, 1540111, 1540113,
            1540114, 1540115, 1540118, 1540119, 1572869, 1572870, 1572878, 1572879,
            1572881, 1572882, 1572883, 1572886, 1572887, 1605637, 1605638, 1605646,
            1605647, 1605649, 1605650, 1605651, 1605654, 1605655, 1736705, 1736707,
            1736708, 1736709, 1736710, 1736711, 1736712, 1736713, 1736714, 1736715,
            1736716, 1736717, 1736718, 1736719, 1736720, 1736721, 1736722, 1736723,
            1736724, 1736725, 1736726, 1736727, 1736728, 1736729, 1736730, 1736731,
            1736732, 1441822, 1802269, 1867776, 1900545, 1867776, 1900545, 1867776,
            1900545, 1966096, 65536, 98305, 294918, 360455, 425993, 491531, 2261006,
            524303, 720916, 983067, 1409053, 2097152, 2129921, 2097152, 2129921, 2097152,
            2129921, 2293773, 655374, 655375, 622606, 622607, 2392082, 2490387, 2424842,
            2424843, 655374, 655375, 622606, 622607, 2523146, 2523147, 655374, 655375,
            622606, 622607, 655374, 655375, 622606, 622607, 2818060, 65536, 98305,
            294918, 360455, 425993, 491531, 2261006, 524303, 720916, 983067, 1409053,
            2981916, 1409053, 3047424, 3080193, 3047424, 3080193, 3047424, 3080193,
            3145728, 3178497, 3145728, 3178497, 3145728, 3178497,
        ],
        shift_term_offsets: &[
            0, 1, 3, 5, 7, 7, 7, 8, 8, 17, 17, 17, 17, 17, 17, 17, 19, 19, 21, 23, 23,
            23, 23, 25, 27, 29, 30, 30, 30, 40, 40, 43, 45, 47, 48, 48, 49, 49, 50, 52,
            54, 56, 56, 57, 85, 94, 103, 112, 121, 130, 130, 130, 130, 158, 158, 159,
            159, 161, 163, 165, 166, 168, 168, 177, 179, 181, 183, 183, 183, 183, 184,
            186, 188, 190, 192, 194, 196, 198, 200, 202, 202, 204, 206, 206, 206, 206,
            207, 209, 209, 218, 218, 220, 220, 222, 224, 226, 228, 230, 232,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2147680256, 2147680263, 2147745809, 262176, 2147647505, 163872, 2147614737,
            131104, 2150596609, 2150596610, 2150596613, 2149679112, 2149711884,
            2149744653, 2150105102, 2150170642, 2150203411, 2150236180, 2261021,
            2148040718, 2148171805, 2148073500, 2148139037, 2148106269, 2148302854,
            2148368391, 2148401169, 2150268949, 2150400022, 917536, 2147647505, 163872,
            2147614737, 131104, 2149548033, 2149548034, 2149548037, 2149679112,
            2149711884, 2149744653, 2150105102, 2150170642, 2150203411, 2150236180,
            2261021, 2148630531, 2148696068, 2150432785, 2949152, 2147647505, 163872,
            2147614737, 131104, 2148827139, 2148696068, 2148859921, 1376288, 2147647505,
            163872, 2147614737, 131104, 2149318664, 2149154825, 2149187607, 2149253144,
            1671193, 2149122058, 2148990987, 1507354, 1507355, 1507357, 2149023755,
            1540122, 1540123, 1540125, 2149056523, 1572890, 1572891, 1572893, 2149089291,
            1605658, 1605659, 1605661, 2149220361, 1736729, 2149416977, 1933344,
            2147647505, 163872, 2147614737, 131104, 2149482503, 2149515281, 2031648,
            2150498305, 2150498306, 2150498309, 2149679112, 2149711884, 2149744653,
            2150105102, 2150170642, 2150203411, 2150236180, 2261021, 2149646353, 2162720,
            2147647505, 163872, 2147614737, 131104, 2359326, 2149842975, 2149810204,
            2148139037, 2148106269, 2150072335, 2588704, 2149908496, 2424864, 2149941276,
            2148139037, 2148106269, 2150006800, 2523168, 2150039580, 2148139037,
            2148106269, 2150137884, 2148139037, 2148106269, 2150334471, 2150367249,
            2883616, 2149548033, 2149548034, 2149548037, 2149679112, 2149711884,
            2149744653, 2150105102, 2150170642, 2150203411, 2150236180, 2261021,
            2149318664, 2149646353, 2162720, 2147647505, 163872, 2147614737, 131104,
            2149646353, 2162720, 2147647505, 163872, 2147614737, 131104,
        ],
        shift_nonterm_offsets: &[
            0, 0, 4, 6, 8, 8, 8, 8, 8, 19, 19, 19, 19, 19, 19, 19, 21, 21, 23, 24, 24,
            24, 24, 30, 32, 34, 34, 34, 34, 45, 45, 49, 51, 53, 53, 53, 53, 53, 53, 57,
            59, 61, 61, 62, 66, 67, 71, 75, 79, 83, 83, 83, 83, 85, 85, 85, 85, 87, 89,
            91, 91, 94, 94, 105, 107, 109, 111, 111, 111, 111, 113, 115, 116, 118, 120,
            122, 123, 125, 127, 128, 128, 130, 131, 131, 131, 131, 131, 134, 134, 145,
            145, 146, 146, 148, 150, 152, 154, 156, 158,
        ],
        reduce_data: &[
            6, 1, 99, 7, 1, 99, 9, 1, 99, 11, 1, 99, 14, 1, 99, 15, 1, 99, 20, 1, 99, 27,
            1, 99, 29, 1, 99, 6, 1, 99, 7, 1, 99, 9, 1, 99, 11, 1, 99, 14, 1, 99, 15, 1,
            99, 20, 1, 99, 27, 1, 99, 29, 1, 99, 6, 1, 99, 7, 1, 99, 9, 1, 99, 11, 1, 99,
            14, 1, 99, 15, 1, 99, 20, 1, 99, 27, 1, 99, 29, 1, 99, 6, 1, 46, 7, 1, 46, 9,
            1, 46, 11, 1, 46, 12, 1, 46, 14, 1, 46, 15, 1, 46, 16, 1, 46, 20, 1, 46, 21,
            1, 46, 27, 1, 46, 28, 1, 46, 29, 1, 46, 32, 1, 46, 6, 1, 47, 7, 1, 47, 9, 1,
            47, 11, 1, 47, 12, 1, 47, 14, 1, 47, 15, 1, 47, 16, 1, 47, 20, 1, 47, 21, 1,
            47, 27, 1, 47, 28, 1, 47, 29, 1, 47, 32, 1, 47, 0, 1, 49, 1, 1, 49, 12, 1,
            49, 21, 1, 49, 28, 1, 49, 32, 1, 49, 0, 1, 50, 1, 1, 50, 12, 1, 50, 21, 1,
            50, 28, 1, 50, 32, 1, 50, 0, 1, 48, 1, 1, 48, 12, 1, 48, 21, 1, 48, 28, 1,
            48, 32, 1, 48, 0, 1, 95, 1, 1, 95, 12, 1, 95, 13, 1, 95, 14, 1, 38, 15, 1,
            38, 18, 1, 95, 19, 1, 95, 21, 1, 95, 28, 1, 95, 32, 1, 95, 0, 1, 37, 1, 1,
            37, 12, 1, 37, 13, 1, 37, 18, 1, 37, 19, 1, 37, 21, 1, 37, 28, 1, 37, 32, 1,
            37, 0, 1, 93, 1, 1, 93, 12, 1, 93, 13, 1, 93, 14, 1, 93, 15, 1, 93, 18, 1,
            93, 19, 1, 93, 21, 1, 93, 28, 1, 93, 32, 1, 93, 0, 1, 92, 1, 1, 92, 12, 1,
            92, 13, 1, 92, 14, 1, 92, 15, 1, 92, 18, 1, 92, 19, 1, 92, 21, 1, 92, 28, 1,
            92, 32, 1, 92, 0, 1, 36, 1, 1, 36, 12, 1, 36, 13, 1, 36, 18, 1, 36, 19, 1,
            36, 21, 1, 36, 28, 1, 36, 32, 1, 36, 6, 1, 99, 7, 1, 99, 9, 1, 99, 11, 1, 99,
            14, 1, 99, 15, 1, 99, 20, 1, 99, 21, 1, 99, 27, 1, 99, 29, 1, 99, 6, 1, 99,
            7, 1, 99, 9, 1, 99, 11, 1, 99, 14, 1, 99, 15, 1, 99, 20, 1, 99, 21, 1, 99,
            27, 1, 99, 29, 1, 99, 6, 1, 99, 7, 1, 99, 9, 1, 99, 11, 1, 99, 14, 1, 99, 15,
            1, 99, 20, 1, 99, 21, 1, 99, 27, 1, 99, 29, 1, 99, 0, 1, 15, 1, 1, 15, 12, 1,
            15, 21, 1, 15, 28, 1, 15, 32, 1, 15, 12, 1, 51, 21, 1, 51, 0, 1, 14, 1, 1,
            14, 12, 1, 14, 21, 1, 14, 28, 1, 14, 32, 1, 14, 28, 1, 99, 29, 1, 99, 28, 1,
            99, 29, 1, 99, 28, 1, 99, 29, 1, 99, 0, 1, 10, 1, 1, 10, 12, 1, 10, 21, 1,
            10, 28, 1, 10, 32, 1, 10, 0, 1, 9, 1, 1, 9, 12, 1, 9, 21, 1, 9, 28, 1, 9, 32,
            1, 9, 28, 1, 11, 29, 1, 99, 29, 1, 99, 29, 1, 99, 28, 1, 12, 29, 1, 57, 1, 1,
            29, 3, 1, 29, 4, 1, 29, 5, 1, 29, 6, 1, 29, 7, 1, 29, 8, 1, 29, 9, 1, 29, 10,
            1, 29, 11, 1, 29, 12, 1, 29, 13, 1, 29, 14, 1, 29, 15, 1, 29, 16, 1, 29, 17,
            1, 29, 18, 1, 29, 19, 1, 29, 20, 1, 29, 21, 1, 29, 22, 1, 29, 23, 1, 29, 24,
            1, 29, 25, 1, 29, 26, 1, 29, 27, 1, 29, 28, 1, 29, 29, 1, 29, 30, 1, 29, 1,
            1, 19, 3, 1, 19, 4, 1, 19, 5, 1, 19, 6, 1, 19, 7, 1, 19, 8, 1, 19, 9, 1, 19,
            10, 1, 19, 11, 1, 19, 12, 1, 19, 13, 1, 19, 14, 1, 19, 15, 1, 19, 16, 1, 19,
            17, 1, 19, 18, 1, 19, 19, 1, 19, 20, 1, 19, 21, 1, 19, 22, 1, 19, 23, 1, 19,
            24, 1, 19, 25, 1, 19, 26, 1, 19, 27, 1, 19, 28, 1, 19, 29, 1, 19, 30, 1, 19,
            1, 1, 54, 3, 1, 54, 4, 1, 54, 5, 1, 54, 6, 1, 54, 7, 1, 54, 8, 1, 54, 9, 1,
            54, 10, 1, 54, 11, 1, 54, 12, 1, 54, 13, 1, 54, 14, 1, 54, 15, 1, 54, 16, 1,
            54, 17, 1, 54, 18, 1, 54, 19, 1, 54, 20, 1, 54, 21, 1, 54, 22, 1, 54, 23, 1,
            54, 24, 1, 54, 25, 1, 54, 26, 1, 54, 27, 1, 54, 28, 1, 54, 29, 1, 54, 30, 1,
            54, 29, 1, 56, 1, 1, 55, 3, 1, 55, 4, 1, 55, 5, 1, 55, 6, 1, 55, 7, 1, 55, 8,
            1, 55, 9, 1, 55, 10, 1, 55, 11, 1, 55, 12, 1, 55, 13, 1, 55, 14, 1, 55, 15,
            1, 55, 16, 1, 55, 17, 1, 55, 18, 1, 55, 19, 1, 55, 20, 1, 55, 21, 1, 55, 22,
            1, 55, 23, 1, 55, 24, 1, 55, 25, 1, 55, 26, 1, 55, 27, 1, 55, 28, 1, 55, 29,
            1, 55, 30, 1, 55, 0, 1, 18, 1, 1, 18, 12, 1, 18, 16, 1, 18, 21, 1, 18, 28, 1,
            18, 32, 1, 18, 16, 1, 99, 16, 1, 99, 16, 1, 99, 6, 1, 99, 7, 1, 99, 9, 1, 99,
            11, 1, 99, 14, 1, 99, 15, 1, 99, 20, 1, 99, 27, 1, 99, 29, 1, 99, 12, 1, 13,
            28, 1, 13, 12, 1, 99, 21, 1, 99, 12, 1, 99, 21, 1, 99, 12, 1, 99, 21, 1, 99,
            12, 1, 17, 21, 1, 17, 28, 1, 17, 32, 1, 17, 0, 1, 3, 1, 1, 3, 12, 1, 3, 21,
            1, 3, 28, 1, 3, 32, 1, 3, 0, 1, 4, 1, 1, 4, 12, 1, 4, 21, 1, 4, 28, 1, 4, 32,
            1, 4, 0, 1, 98, 1, 1, 98, 12, 1, 98, 18, 1, 98, 19, 1, 98, 21, 1, 98, 28, 1,
            98, 32, 1, 98, 0, 1, 96, 1, 1, 96, 12, 1, 96, 18, 1, 96, 19, 1, 96, 21, 1,
            96, 28, 1, 96, 32, 1, 96, 0, 1, 99, 1, 1, 99, 12, 1, 99, 21, 1, 99, 28, 1,
            99, 32, 1, 99, 14, 1, 99, 15, 1, 99, 0, 1, 40, 1, 1, 40, 12, 1, 40, 21, 1,
            40, 28, 1, 40, 32, 1, 40, 14, 1, 99, 15, 1, 99, 0, 1, 41, 1, 1, 41, 12, 1,
            41, 21, 1, 41, 28, 1, 41, 32, 1, 41, 0, 1, 33, 1, 1, 33, 12, 1, 33, 21, 1,
            33, 28, 1, 33, 32, 1, 33, 0, 1, 35, 1, 1, 35, 12, 1, 35, 13, 1, 35, 18, 1,
            35, 19, 1, 35, 21, 1, 35, 28, 1, 35, 32, 1, 35, 0, 1, 5, 1, 1, 5, 12, 1, 5,
            21, 1, 5, 28, 1, 5, 32, 1, 5, 0, 1, 6, 1, 1, 6, 12, 1, 6, 21, 1, 6, 28, 1, 6,
            32, 1, 6, 0, 1, 7, 1, 1, 7, 12, 1, 7, 21, 1, 7, 28, 1, 7, 32, 1, 7, 21, 1,
            53, 6, 1, 99, 7, 1, 99, 9, 1, 99, 11, 1, 99, 14, 1, 99, 15, 1, 99, 20, 1, 99,
            27, 1, 99, 29, 1, 99, 12, 1, 52, 21, 1, 52, 21, 1, 16, 0, 1, 8, 1, 1, 8, 12,
            1, 8, 21, 1, 8, 28, 1, 8, 32, 1, 8, 12, 1, 99, 28, 1, 99, 12, 1, 99, 28, 1,
            99, 12, 1, 99, 28, 1, 99, 32, 1, 99, 32, 1, 99, 32, 1, 99,
        ],
        reduce_offsets: &[
            0, 0, 27, 54, 81, 123, 165, 165, 165, 165, 165, 183, 183, 201, 201, 219, 219,
            252, 252, 279, 312, 345, 372, 402, 432, 462, 462, 480, 486, 486, 504, 510,
            516, 522, 522, 540, 540, 558, 561, 564, 567, 570, 573, 573, 576, 576, 576,
            576, 576, 576, 663, 750, 837, 840, 927, 927, 948, 951, 954, 957, 957, 984,
            990, 990, 996, 1002, 1008, 1020, 1038, 1056, 1080, 1080, 1104, 1122, 1128,
            1128, 1146, 1152, 1152, 1170, 1188, 1188, 1215, 1233, 1251, 1269, 1272, 1299,
            1305, 1305, 1308, 1308, 1326, 1332, 1338, 1344, 1347, 1350, 1353,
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
        static ACTIONS: [u32; 3332usize] = Parser::__ROWS.actions::<3332usize>(34usize);
        static GOTOS: [u16; 3332usize] = Parser::__ROWS.gotos::<3332usize>(34usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 34usize,
            goto_width: 34usize,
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
            }; 101usize];
            let mut i = 0;
            while i < 101usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 98usize];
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
                                let mut values = [const { None }; 3332usize];
                                values[33] = Some(
                                    TermAction::Shift(ShiftTarget::new(1, true)),
                                );
                                values[34] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[35] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[40] = Some(TermAction::Reduce(99));
                                values[41] = Some(TermAction::Reduce(99));
                                values[43] = Some(TermAction::Reduce(99));
                                values[45] = Some(TermAction::Reduce(99));
                                values[48] = Some(TermAction::Reduce(99));
                                values[49] = Some(TermAction::Reduce(99));
                                values[54] = Some(TermAction::Reduce(99));
                                values[61] = Some(TermAction::Reduce(99));
                                values[63] = Some(TermAction::Reduce(99));
                                values[68] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[69] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[74] = Some(TermAction::Reduce(99));
                                values[75] = Some(TermAction::Reduce(99));
                                values[77] = Some(TermAction::Reduce(99));
                                values[79] = Some(TermAction::Reduce(99));
                                values[82] = Some(TermAction::Reduce(99));
                                values[83] = Some(TermAction::Reduce(99));
                                values[88] = Some(TermAction::Reduce(99));
                                values[95] = Some(TermAction::Reduce(99));
                                values[97] = Some(TermAction::Reduce(99));
                                values[102] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[103] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[108] = Some(TermAction::Reduce(99));
                                values[109] = Some(TermAction::Reduce(99));
                                values[111] = Some(TermAction::Reduce(99));
                                values[113] = Some(TermAction::Reduce(99));
                                values[116] = Some(TermAction::Reduce(99));
                                values[117] = Some(TermAction::Reduce(99));
                                values[122] = Some(TermAction::Reduce(99));
                                values[129] = Some(TermAction::Reduce(99));
                                values[131] = Some(TermAction::Reduce(99));
                                values[142] = Some(TermAction::Reduce(46));
                                values[143] = Some(TermAction::Reduce(46));
                                values[145] = Some(TermAction::Reduce(46));
                                values[147] = Some(TermAction::Reduce(46));
                                values[148] = Some(TermAction::Reduce(46));
                                values[150] = Some(TermAction::Reduce(46));
                                values[151] = Some(TermAction::Reduce(46));
                                values[152] = Some(TermAction::Reduce(46));
                                values[156] = Some(TermAction::Reduce(46));
                                values[157] = Some(TermAction::Reduce(46));
                                values[163] = Some(TermAction::Reduce(46));
                                values[164] = Some(TermAction::Reduce(46));
                                values[165] = Some(TermAction::Reduce(46));
                                values[168] = Some(TermAction::Reduce(46));
                                values[176] = Some(TermAction::Reduce(47));
                                values[177] = Some(TermAction::Reduce(47));
                                values[179] = Some(TermAction::Reduce(47));
                                values[181] = Some(TermAction::Reduce(47));
                                values[182] = Some(TermAction::Reduce(47));
                                values[184] = Some(TermAction::Reduce(47));
                                values[185] = Some(TermAction::Reduce(47));
                                values[186] = Some(TermAction::Reduce(47));
                                values[190] = Some(TermAction::Reduce(47));
                                values[191] = Some(TermAction::Reduce(47));
                                values[197] = Some(TermAction::Reduce(47));
                                values[198] = Some(TermAction::Reduce(47));
                                values[199] = Some(TermAction::Reduce(47));
                                values[202] = Some(TermAction::Reduce(47));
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
                                    TermAction::Shift(ShiftTarget::new(69, false)),
                                );
                                values[287] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[292] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[299] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[301] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
                                values[340] = Some(TermAction::Reduce(49));
                                values[341] = Some(TermAction::Reduce(49));
                                values[352] = Some(TermAction::Reduce(49));
                                values[361] = Some(TermAction::Reduce(49));
                                values[368] = Some(TermAction::Reduce(49));
                                values[372] = Some(TermAction::Reduce(49));
                                values[408] = Some(TermAction::Reduce(50));
                                values[409] = Some(TermAction::Reduce(50));
                                values[420] = Some(TermAction::Reduce(50));
                                values[429] = Some(TermAction::Reduce(50));
                                values[436] = Some(TermAction::Reduce(50));
                                values[440] = Some(TermAction::Reduce(50));
                                values[476] = Some(TermAction::Reduce(48));
                                values[477] = Some(TermAction::Reduce(48));
                                values[488] = Some(TermAction::Reduce(48));
                                values[497] = Some(TermAction::Reduce(48));
                                values[504] = Some(TermAction::Reduce(48));
                                values[508] = Some(TermAction::Reduce(48));
                                values[524] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[525] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[544] = Some(TermAction::Reduce(95));
                                values[545] = Some(TermAction::Reduce(95));
                                values[556] = Some(TermAction::Reduce(95));
                                values[557] = Some(TermAction::Reduce(95));
                                values[558] = Some(TermAction::Reduce(38));
                                values[559] = Some(TermAction::Reduce(38));
                                values[562] = Some(TermAction::Reduce(95));
                                values[563] = Some(TermAction::Reduce(95));
                                values[565] = Some(TermAction::Reduce(95));
                                values[572] = Some(TermAction::Reduce(95));
                                values[576] = Some(TermAction::Reduce(95));
                                values[592] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[593] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[612] = Some(TermAction::Reduce(37));
                                values[613] = Some(TermAction::Reduce(37));
                                values[624] = Some(TermAction::Reduce(37));
                                values[625] = Some(TermAction::Reduce(37));
                                values[626] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[627] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[630] = Some(TermAction::Reduce(37));
                                values[631] = Some(TermAction::Reduce(37));
                                values[633] = Some(TermAction::Reduce(37));
                                values[640] = Some(TermAction::Reduce(37));
                                values[644] = Some(TermAction::Reduce(37));
                                values[646] = Some(TermAction::Reduce(93));
                                values[647] = Some(TermAction::Reduce(93));
                                values[658] = Some(TermAction::Reduce(93));
                                values[659] = Some(TermAction::Reduce(93));
                                values[660] = Some(TermAction::Reduce(93));
                                values[661] = Some(TermAction::Reduce(93));
                                values[664] = Some(TermAction::Reduce(93));
                                values[665] = Some(TermAction::Reduce(93));
                                values[667] = Some(TermAction::Reduce(93));
                                values[674] = Some(TermAction::Reduce(93));
                                values[678] = Some(TermAction::Reduce(93));
                                values[680] = Some(TermAction::Reduce(92));
                                values[681] = Some(TermAction::Reduce(92));
                                values[692] = Some(TermAction::Reduce(92));
                                values[693] = Some(TermAction::Reduce(92));
                                values[694] = Some(TermAction::Reduce(92));
                                values[695] = Some(TermAction::Reduce(92));
                                values[698] = Some(TermAction::Reduce(92));
                                values[699] = Some(TermAction::Reduce(92));
                                values[701] = Some(TermAction::Reduce(92));
                                values[708] = Some(TermAction::Reduce(92));
                                values[712] = Some(TermAction::Reduce(92));
                                values[714] = Some(TermAction::Reduce(36));
                                values[715] = Some(TermAction::Reduce(36));
                                values[726] = Some(TermAction::Reduce(36));
                                values[727] = Some(TermAction::Reduce(36));
                                values[732] = Some(TermAction::Reduce(36));
                                values[733] = Some(TermAction::Reduce(36));
                                values[735] = Some(TermAction::Reduce(36));
                                values[742] = Some(TermAction::Reduce(36));
                                values[746] = Some(TermAction::Reduce(36));
                                values[748] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[749] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, false)),
                                );
                                values[754] = Some(TermAction::Reduce(99));
                                values[755] = Some(TermAction::Reduce(99));
                                values[757] = Some(TermAction::Reduce(99));
                                values[759] = Some(TermAction::Reduce(99));
                                values[762] = Some(TermAction::Reduce(99));
                                values[763] = Some(TermAction::Reduce(99));
                                values[768] = Some(TermAction::Reduce(99));
                                values[769] = Some(TermAction::Reduce(99));
                                values[775] = Some(TermAction::Reduce(99));
                                values[777] = Some(TermAction::Reduce(99));
                                values[782] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[783] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, false)),
                                );
                                values[788] = Some(TermAction::Reduce(99));
                                values[789] = Some(TermAction::Reduce(99));
                                values[791] = Some(TermAction::Reduce(99));
                                values[793] = Some(TermAction::Reduce(99));
                                values[796] = Some(TermAction::Reduce(99));
                                values[797] = Some(TermAction::Reduce(99));
                                values[802] = Some(TermAction::Reduce(99));
                                values[803] = Some(TermAction::Reduce(99));
                                values[809] = Some(TermAction::Reduce(99));
                                values[811] = Some(TermAction::Reduce(99));
                                values[816] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[817] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, false)),
                                );
                                values[822] = Some(TermAction::Reduce(99));
                                values[823] = Some(TermAction::Reduce(99));
                                values[825] = Some(TermAction::Reduce(99));
                                values[827] = Some(TermAction::Reduce(99));
                                values[830] = Some(TermAction::Reduce(99));
                                values[831] = Some(TermAction::Reduce(99));
                                values[836] = Some(TermAction::Reduce(99));
                                values[837] = Some(TermAction::Reduce(99));
                                values[843] = Some(TermAction::Reduce(99));
                                values[845] = Some(TermAction::Reduce(99));
                                values[871] = Some(
                                    TermAction::Shift(ShiftTarget::new(26, false)),
                                );
                                values[884] = Some(TermAction::Reduce(15));
                                values[885] = Some(TermAction::Reduce(15));
                                values[896] = Some(TermAction::Reduce(15));
                                values[905] = Some(TermAction::Reduce(15));
                                values[912] = Some(TermAction::Reduce(15));
                                values[916] = Some(TermAction::Reduce(15));
                                values[930] = Some(TermAction::Reduce(51));
                                values[939] = Some(TermAction::Reduce(51));
                                values[958] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[959] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[961] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[963] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[966] = Some(
                                    TermAction::Shift(ShiftTarget::new(69, false)),
                                );
                                values[967] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[972] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[973] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, false)),
                                );
                                values[979] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[981] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
                                values[986] = Some(TermAction::Reduce(14));
                                values[987] = Some(TermAction::Reduce(14));
                                values[998] = Some(TermAction::Reduce(14));
                                values[1007] = Some(TermAction::Reduce(14));
                                values[1014] = Some(TermAction::Reduce(14));
                                values[1018] = Some(TermAction::Reduce(14));
                                values[1020] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, false)),
                                );
                                values[1021] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, false)),
                                );
                                values[1048] = Some(TermAction::Reduce(99));
                                values[1049] = Some(TermAction::Reduce(99));
                                values[1051] = Some(
                                    TermAction::Shift(ShiftTarget::new(33, true)),
                                );
                                values[1054] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, false)),
                                );
                                values[1055] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, false)),
                                );
                                values[1082] = Some(TermAction::Reduce(99));
                                values[1083] = Some(TermAction::Reduce(99));
                                values[1088] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, false)),
                                );
                                values[1089] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, false)),
                                );
                                values[1116] = Some(TermAction::Reduce(99));
                                values[1117] = Some(TermAction::Reduce(99));
                                values[1150] = Some(
                                    TermAction::Shift(ShiftTarget::new(34, false)),
                                );
                                values[1156] = Some(TermAction::Reduce(10));
                                values[1157] = Some(TermAction::Reduce(10));
                                values[1168] = Some(TermAction::Reduce(10));
                                values[1177] = Some(TermAction::Reduce(10));
                                values[1184] = Some(TermAction::Reduce(10));
                                values[1188] = Some(TermAction::Reduce(10));
                                values[1218] = Some(
                                    TermAction::Shift(ShiftTarget::new(36, false)),
                                );
                                values[1224] = Some(TermAction::Reduce(9));
                                values[1225] = Some(TermAction::Reduce(9));
                                values[1236] = Some(TermAction::Reduce(9));
                                values[1245] = Some(TermAction::Reduce(9));
                                values[1252] = Some(TermAction::Reduce(9));
                                values[1256] = Some(TermAction::Reduce(9));
                                values[1270] = Some(
                                    TermAction::Shift(ShiftTarget::new(38, false)),
                                );
                                values[1286] = Some(TermAction::Reduce(11));
                                values[1292] = Some(
                                    TermAction::Shift(ShiftTarget::new(39, false)),
                                );
                                values[1293] = Some(
                                    TermAction::Shift(ShiftTarget::new(40, false)),
                                );
                                values[1321] = Some(TermAction::Reduce(99));
                                values[1326] = Some(
                                    TermAction::Shift(ShiftTarget::new(39, false)),
                                );
                                values[1327] = Some(
                                    TermAction::Shift(ShiftTarget::new(40, false)),
                                );
                                values[1355] = Some(TermAction::Reduce(99));
                                values[1360] = Some(
                                    TermAction::Shift(ShiftTarget::new(39, false)),
                                );
                                values[1361] = Some(
                                    TermAction::Shift(ShiftTarget::new(40, false)),
                                );
                                values[1389] = Some(TermAction::Reduce(99));
                                values[1422] = Some(TermAction::Reduce(12));
                                values[1457] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
                                values[1463] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1465] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1466] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1467] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1468] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1469] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1470] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1471] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1472] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1473] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1474] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1475] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1476] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1477] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1478] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1479] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1480] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1481] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1482] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1483] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1484] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1485] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1486] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1487] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1488] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1489] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1490] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1491] = Some(TermAction::Reduce(57));
                                values[1492] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1500] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1501] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1502] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1503] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1504] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1505] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1522] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1525] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1526] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1535] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1536] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1544] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1545] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1547] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1548] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1549] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1552] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
                                );
                                values[1553] = Some(
                                    TermAction::Shift(ShiftTarget::new(46, false)),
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
                                values[1667] = Some(TermAction::Reduce(29));
                                values[1669] = Some(TermAction::Reduce(29));
                                values[1670] = Some(TermAction::Reduce(29));
                                values[1671] = Some(TermAction::Reduce(29));
                                values[1672] = Some(TermAction::Reduce(29));
                                values[1673] = Some(TermAction::Reduce(29));
                                values[1674] = Some(TermAction::Reduce(29));
                                values[1675] = Some(TermAction::Reduce(29));
                                values[1676] = Some(TermAction::Reduce(29));
                                values[1677] = Some(TermAction::Reduce(29));
                                values[1678] = Some(TermAction::Reduce(29));
                                values[1679] = Some(TermAction::Reduce(29));
                                values[1680] = Some(TermAction::Reduce(29));
                                values[1681] = Some(TermAction::Reduce(29));
                                values[1682] = Some(TermAction::Reduce(29));
                                values[1683] = Some(TermAction::Reduce(29));
                                values[1684] = Some(TermAction::Reduce(29));
                                values[1685] = Some(TermAction::Reduce(29));
                                values[1686] = Some(TermAction::Reduce(29));
                                values[1687] = Some(TermAction::Reduce(29));
                                values[1688] = Some(TermAction::Reduce(29));
                                values[1689] = Some(TermAction::Reduce(29));
                                values[1690] = Some(TermAction::Reduce(29));
                                values[1691] = Some(TermAction::Reduce(29));
                                values[1692] = Some(TermAction::Reduce(29));
                                values[1693] = Some(TermAction::Reduce(29));
                                values[1694] = Some(TermAction::Reduce(29));
                                values[1695] = Some(TermAction::Reduce(29));
                                values[1696] = Some(TermAction::Reduce(29));
                                values[1701] = Some(TermAction::Reduce(19));
                                values[1703] = Some(TermAction::Reduce(19));
                                values[1704] = Some(TermAction::Reduce(19));
                                values[1705] = Some(TermAction::Reduce(19));
                                values[1706] = Some(TermAction::Reduce(19));
                                values[1707] = Some(TermAction::Reduce(19));
                                values[1708] = Some(TermAction::Reduce(19));
                                values[1709] = Some(TermAction::Reduce(19));
                                values[1710] = Some(TermAction::Reduce(19));
                                values[1711] = Some(TermAction::Reduce(19));
                                values[1712] = Some(TermAction::Reduce(19));
                                values[1713] = Some(TermAction::Reduce(19));
                                values[1714] = Some(TermAction::Reduce(19));
                                values[1715] = Some(TermAction::Reduce(19));
                                values[1716] = Some(TermAction::Reduce(19));
                                values[1717] = Some(TermAction::Reduce(19));
                                values[1718] = Some(TermAction::Reduce(19));
                                values[1719] = Some(TermAction::Reduce(19));
                                values[1720] = Some(TermAction::Reduce(19));
                                values[1721] = Some(TermAction::Reduce(19));
                                values[1722] = Some(TermAction::Reduce(19));
                                values[1723] = Some(TermAction::Reduce(19));
                                values[1724] = Some(TermAction::Reduce(19));
                                values[1725] = Some(TermAction::Reduce(19));
                                values[1726] = Some(TermAction::Reduce(19));
                                values[1727] = Some(TermAction::Reduce(19));
                                values[1728] = Some(TermAction::Reduce(19));
                                values[1729] = Some(TermAction::Reduce(19));
                                values[1730] = Some(TermAction::Reduce(19));
                                values[1735] = Some(TermAction::Reduce(54));
                                values[1737] = Some(TermAction::Reduce(54));
                                values[1738] = Some(TermAction::Reduce(54));
                                values[1739] = Some(TermAction::Reduce(54));
                                values[1740] = Some(TermAction::Reduce(54));
                                values[1741] = Some(TermAction::Reduce(54));
                                values[1742] = Some(TermAction::Reduce(54));
                                values[1743] = Some(TermAction::Reduce(54));
                                values[1744] = Some(TermAction::Reduce(54));
                                values[1745] = Some(TermAction::Reduce(54));
                                values[1746] = Some(TermAction::Reduce(54));
                                values[1747] = Some(TermAction::Reduce(54));
                                values[1748] = Some(TermAction::Reduce(54));
                                values[1749] = Some(TermAction::Reduce(54));
                                values[1750] = Some(TermAction::Reduce(54));
                                values[1751] = Some(TermAction::Reduce(54));
                                values[1752] = Some(TermAction::Reduce(54));
                                values[1753] = Some(TermAction::Reduce(54));
                                values[1754] = Some(TermAction::Reduce(54));
                                values[1755] = Some(TermAction::Reduce(54));
                                values[1756] = Some(TermAction::Reduce(54));
                                values[1757] = Some(TermAction::Reduce(54));
                                values[1758] = Some(TermAction::Reduce(54));
                                values[1759] = Some(TermAction::Reduce(54));
                                values[1760] = Some(TermAction::Reduce(54));
                                values[1761] = Some(TermAction::Reduce(54));
                                values[1762] = Some(TermAction::Reduce(54));
                                values[1763] = Some(TermAction::Reduce(54));
                                values[1764] = Some(TermAction::Reduce(54));
                                values[1769] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1771] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1772] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1773] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1774] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1775] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1776] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1777] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1778] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1779] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1780] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1781] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1782] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1783] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1784] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1785] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1786] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1787] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1788] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1789] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1790] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1791] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1792] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1793] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1794] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1795] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1796] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1797] = Some(TermAction::Reduce(56));
                                values[1798] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1803] = Some(TermAction::Reduce(55));
                                values[1805] = Some(TermAction::Reduce(55));
                                values[1806] = Some(TermAction::Reduce(55));
                                values[1807] = Some(TermAction::Reduce(55));
                                values[1808] = Some(TermAction::Reduce(55));
                                values[1809] = Some(TermAction::Reduce(55));
                                values[1810] = Some(TermAction::Reduce(55));
                                values[1811] = Some(TermAction::Reduce(55));
                                values[1812] = Some(TermAction::Reduce(55));
                                values[1813] = Some(TermAction::Reduce(55));
                                values[1814] = Some(TermAction::Reduce(55));
                                values[1815] = Some(TermAction::Reduce(55));
                                values[1816] = Some(TermAction::Reduce(55));
                                values[1817] = Some(TermAction::Reduce(55));
                                values[1818] = Some(TermAction::Reduce(55));
                                values[1819] = Some(TermAction::Reduce(55));
                                values[1820] = Some(TermAction::Reduce(55));
                                values[1821] = Some(TermAction::Reduce(55));
                                values[1822] = Some(TermAction::Reduce(55));
                                values[1823] = Some(TermAction::Reduce(55));
                                values[1824] = Some(TermAction::Reduce(55));
                                values[1825] = Some(TermAction::Reduce(55));
                                values[1826] = Some(TermAction::Reduce(55));
                                values[1827] = Some(TermAction::Reduce(55));
                                values[1828] = Some(TermAction::Reduce(55));
                                values[1829] = Some(TermAction::Reduce(55));
                                values[1830] = Some(TermAction::Reduce(55));
                                values[1831] = Some(TermAction::Reduce(55));
                                values[1832] = Some(TermAction::Reduce(55));
                                values[1865] = Some(
                                    TermAction::Shift(ShiftTarget::new(55, false)),
                                );
                                values[1870] = Some(TermAction::Reduce(18));
                                values[1871] = Some(TermAction::Reduce(18));
                                values[1882] = Some(TermAction::Reduce(18));
                                values[1886] = Some(TermAction::Reduce(18));
                                values[1891] = Some(TermAction::Reduce(18));
                                values[1898] = Some(TermAction::Reduce(18));
                                values[1902] = Some(TermAction::Reduce(18));
                                values[1904] = Some(
                                    TermAction::Shift(ShiftTarget::new(57, false)),
                                );
                                values[1905] = Some(
                                    TermAction::Shift(ShiftTarget::new(58, false)),
                                );
                                values[1920] = Some(TermAction::Reduce(99));
                                values[1938] = Some(
                                    TermAction::Shift(ShiftTarget::new(57, false)),
                                );
                                values[1939] = Some(
                                    TermAction::Shift(ShiftTarget::new(58, false)),
                                );
                                values[1954] = Some(TermAction::Reduce(99));
                                values[1972] = Some(
                                    TermAction::Shift(ShiftTarget::new(57, false)),
                                );
                                values[1973] = Some(
                                    TermAction::Shift(ShiftTarget::new(58, false)),
                                );
                                values[1988] = Some(TermAction::Reduce(99));
                                values[2022] = Some(
                                    TermAction::Shift(ShiftTarget::new(60, false)),
                                );
                                values[2040] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[2041] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[2046] = Some(TermAction::Reduce(99));
                                values[2047] = Some(TermAction::Reduce(99));
                                values[2049] = Some(TermAction::Reduce(99));
                                values[2051] = Some(TermAction::Reduce(99));
                                values[2054] = Some(TermAction::Reduce(99));
                                values[2055] = Some(TermAction::Reduce(99));
                                values[2060] = Some(TermAction::Reduce(99));
                                values[2067] = Some(TermAction::Reduce(99));
                                values[2069] = Some(TermAction::Reduce(99));
                                values[2086] = Some(TermAction::Reduce(13));
                                values[2102] = Some(TermAction::Reduce(13));
                                values[2114] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2115] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[2117] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[2119] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[2122] = Some(
                                    TermAction::Shift(ShiftTarget::new(69, false)),
                                );
                                values[2123] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[2128] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[2135] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[2137] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
                                values[2142] = Some(
                                    TermAction::Shift(ShiftTarget::new(64, false)),
                                );
                                values[2143] = Some(
                                    TermAction::Shift(ShiftTarget::new(65, false)),
                                );
                                values[2154] = Some(TermAction::Reduce(99));
                                values[2163] = Some(TermAction::Reduce(99));
                                values[2176] = Some(
                                    TermAction::Shift(ShiftTarget::new(64, false)),
                                );
                                values[2177] = Some(
                                    TermAction::Shift(ShiftTarget::new(65, false)),
                                );
                                values[2188] = Some(TermAction::Reduce(99));
                                values[2197] = Some(TermAction::Reduce(99));
                                values[2210] = Some(
                                    TermAction::Shift(ShiftTarget::new(64, false)),
                                );
                                values[2211] = Some(
                                    TermAction::Shift(ShiftTarget::new(65, false)),
                                );
                                values[2222] = Some(TermAction::Reduce(99));
                                values[2231] = Some(TermAction::Reduce(99));
                                values[2256] = Some(TermAction::Reduce(17));
                                values[2265] = Some(TermAction::Reduce(17));
                                values[2272] = Some(TermAction::Reduce(17));
                                values[2276] = Some(TermAction::Reduce(17));
                                values[2278] = Some(TermAction::Reduce(3));
                                values[2279] = Some(TermAction::Reduce(3));
                                values[2290] = Some(TermAction::Reduce(3));
                                values[2299] = Some(TermAction::Reduce(3));
                                values[2306] = Some(TermAction::Reduce(3));
                                values[2310] = Some(TermAction::Reduce(3));
                                values[2312] = Some(TermAction::Reduce(4));
                                values[2313] = Some(TermAction::Reduce(4));
                                values[2324] = Some(TermAction::Reduce(4));
                                values[2333] = Some(TermAction::Reduce(4));
                                values[2340] = Some(TermAction::Reduce(4));
                                values[2344] = Some(TermAction::Reduce(4));
                                values[2346] = Some(TermAction::Reduce(98));
                                values[2347] = Some(TermAction::Reduce(98));
                                values[2358] = Some(TermAction::Reduce(98));
                                values[2359] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[2364] = Some(TermAction::Reduce(98));
                                values[2365] = Some(TermAction::Reduce(98));
                                values[2367] = Some(TermAction::Reduce(98));
                                values[2374] = Some(TermAction::Reduce(98));
                                values[2378] = Some(TermAction::Reduce(98));
                                values[2394] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2395] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2414] = Some(TermAction::Reduce(96));
                                values[2415] = Some(TermAction::Reduce(96));
                                values[2426] = Some(TermAction::Reduce(96));
                                values[2428] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2429] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2432] = Some(TermAction::Reduce(96));
                                values[2433] = Some(TermAction::Reduce(96));
                                values[2435] = Some(TermAction::Reduce(96));
                                values[2442] = Some(TermAction::Reduce(96));
                                values[2446] = Some(TermAction::Reduce(96));
                                values[2448] = Some(TermAction::Reduce(99));
                                values[2449] = Some(TermAction::Reduce(99));
                                values[2460] = Some(TermAction::Reduce(99));
                                values[2466] = Some(
                                    TermAction::Shift(ShiftTarget::new(73, false)),
                                );
                                values[2467] = Some(
                                    TermAction::Shift(ShiftTarget::new(76, false)),
                                );
                                values[2469] = Some(TermAction::Reduce(99));
                                values[2476] = Some(TermAction::Reduce(99));
                                values[2480] = Some(TermAction::Reduce(99));
                                values[2492] = Some(
                                    TermAction::Shift(ShiftTarget::new(74, false)),
                                );
                                values[2493] = Some(
                                    TermAction::Shift(ShiftTarget::new(74, false)),
                                );
                                values[2496] = Some(TermAction::Reduce(99));
                                values[2497] = Some(TermAction::Reduce(99));
                                values[2530] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2531] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2550] = Some(TermAction::Reduce(40));
                                values[2551] = Some(TermAction::Reduce(40));
                                values[2562] = Some(TermAction::Reduce(40));
                                values[2564] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2565] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2571] = Some(TermAction::Reduce(40));
                                values[2578] = Some(TermAction::Reduce(40));
                                values[2582] = Some(TermAction::Reduce(40));
                                values[2594] = Some(
                                    TermAction::Shift(ShiftTarget::new(77, false)),
                                );
                                values[2595] = Some(
                                    TermAction::Shift(ShiftTarget::new(77, false)),
                                );
                                values[2598] = Some(TermAction::Reduce(99));
                                values[2599] = Some(TermAction::Reduce(99));
                                values[2632] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2633] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2652] = Some(TermAction::Reduce(41));
                                values[2653] = Some(TermAction::Reduce(41));
                                values[2664] = Some(TermAction::Reduce(41));
                                values[2666] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2667] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2673] = Some(TermAction::Reduce(41));
                                values[2680] = Some(TermAction::Reduce(41));
                                values[2684] = Some(TermAction::Reduce(41));
                                values[2686] = Some(TermAction::Reduce(33));
                                values[2687] = Some(TermAction::Reduce(33));
                                values[2698] = Some(TermAction::Reduce(33));
                                values[2707] = Some(TermAction::Reduce(33));
                                values[2714] = Some(TermAction::Reduce(33));
                                values[2718] = Some(TermAction::Reduce(33));
                                values[2734] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2735] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2754] = Some(TermAction::Reduce(35));
                                values[2755] = Some(TermAction::Reduce(35));
                                values[2766] = Some(TermAction::Reduce(35));
                                values[2767] = Some(TermAction::Reduce(35));
                                values[2768] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2769] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2772] = Some(TermAction::Reduce(35));
                                values[2773] = Some(TermAction::Reduce(35));
                                values[2775] = Some(TermAction::Reduce(35));
                                values[2782] = Some(TermAction::Reduce(35));
                                values[2786] = Some(TermAction::Reduce(35));
                                values[2788] = Some(TermAction::Reduce(5));
                                values[2789] = Some(TermAction::Reduce(5));
                                values[2800] = Some(TermAction::Reduce(5));
                                values[2809] = Some(TermAction::Reduce(5));
                                values[2816] = Some(TermAction::Reduce(5));
                                values[2820] = Some(TermAction::Reduce(5));
                                values[2822] = Some(TermAction::Reduce(6));
                                values[2823] = Some(TermAction::Reduce(6));
                                values[2834] = Some(TermAction::Reduce(6));
                                values[2843] = Some(TermAction::Reduce(6));
                                values[2850] = Some(TermAction::Reduce(6));
                                values[2854] = Some(TermAction::Reduce(6));
                                values[2856] = Some(TermAction::Reduce(7));
                                values[2857] = Some(TermAction::Reduce(7));
                                values[2868] = Some(TermAction::Reduce(7));
                                values[2877] = Some(TermAction::Reduce(7));
                                values[2884] = Some(TermAction::Reduce(7));
                                values[2888] = Some(TermAction::Reduce(7));
                                values[2902] = Some(
                                    TermAction::Shift(ShiftTarget::new(86, false)),
                                );
                                values[2911] = Some(TermAction::Reduce(53));
                                values[2924] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[2925] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[2930] = Some(TermAction::Reduce(99));
                                values[2931] = Some(TermAction::Reduce(99));
                                values[2933] = Some(TermAction::Reduce(99));
                                values[2935] = Some(TermAction::Reduce(99));
                                values[2938] = Some(TermAction::Reduce(99));
                                values[2939] = Some(TermAction::Reduce(99));
                                values[2944] = Some(TermAction::Reduce(99));
                                values[2951] = Some(TermAction::Reduce(99));
                                values[2953] = Some(TermAction::Reduce(99));
                                values[2970] = Some(TermAction::Reduce(52));
                                values[2979] = Some(TermAction::Reduce(52));
                                values[2998] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2999] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[3001] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[3003] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[3006] = Some(
                                    TermAction::Shift(ShiftTarget::new(69, false)),
                                );
                                values[3007] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[3012] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[3019] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[3021] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
                                values[3047] = Some(TermAction::Reduce(16));
                                values[3088] = Some(
                                    TermAction::Shift(ShiftTarget::new(91, false)),
                                );
                                values[3089] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
                                values[3094] = Some(TermAction::Reduce(8));
                                values[3095] = Some(TermAction::Reduce(8));
                                values[3106] = Some(TermAction::Reduce(8));
                                values[3115] = Some(TermAction::Reduce(8));
                                values[3122] = Some(TermAction::Reduce(8));
                                values[3126] = Some(TermAction::Reduce(8));
                                values[3128] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, false)),
                                );
                                values[3129] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, false)),
                                );
                                values[3140] = Some(TermAction::Reduce(99));
                                values[3156] = Some(TermAction::Reduce(99));
                                values[3162] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, false)),
                                );
                                values[3163] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, false)),
                                );
                                values[3174] = Some(TermAction::Reduce(99));
                                values[3190] = Some(TermAction::Reduce(99));
                                values[3196] = Some(
                                    TermAction::Shift(ShiftTarget::new(93, false)),
                                );
                                values[3197] = Some(
                                    TermAction::Shift(ShiftTarget::new(94, false)),
                                );
                                values[3208] = Some(TermAction::Reduce(99));
                                values[3224] = Some(TermAction::Reduce(99));
                                values[3230] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, false)),
                                );
                                values[3231] = Some(
                                    TermAction::Shift(ShiftTarget::new(97, false)),
                                );
                                values[3262] = Some(TermAction::Reduce(99));
                                values[3264] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, false)),
                                );
                                values[3265] = Some(
                                    TermAction::Shift(ShiftTarget::new(97, false)),
                                );
                                values[3296] = Some(TermAction::Reduce(99));
                                values[3298] = Some(
                                    TermAction::Shift(ShiftTarget::new(96, false)),
                                );
                                values[3299] = Some(
                                    TermAction::Shift(ShiftTarget::new(97, false)),
                                );
                                values[3330] = Some(TermAction::Reduce(99));
                                values
                            },
                            spans: &[],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 3332usize];
                                values[34] = Some(ShiftTarget::new(6, true));
                                values[41] = Some(ShiftTarget::new(6, true));
                                values[51] = Some(ShiftTarget::new(8, true));
                                values[66] = Some(ShiftTarget::new(8, false));
                                values[85] = Some(ShiftTarget::new(5, true));
                                values[100] = Some(ShiftTarget::new(5, false));
                                values[119] = Some(ShiftTarget::new(4, true));
                                values[134] = Some(ShiftTarget::new(4, false));
                                values[273] = Some(ShiftTarget::new(95, true));
                                values[274] = Some(ShiftTarget::new(95, true));
                                values[277] = Some(ShiftTarget::new(95, true));
                                values[280] = Some(ShiftTarget::new(67, true));
                                values[284] = Some(ShiftTarget::new(68, true));
                                values[285] = Some(ShiftTarget::new(69, true));
                                values[286] = Some(ShiftTarget::new(80, true));
                                values[290] = Some(ShiftTarget::new(82, true));
                                values[291] = Some(ShiftTarget::new(83, true));
                                values[292] = Some(ShiftTarget::new(84, true));
                                values[301] = Some(ShiftTarget::new(69, false));
                                values[524] = Some(ShiftTarget::new(17, true));
                                values[539] = Some(ShiftTarget::new(21, true));
                                values[606] = Some(ShiftTarget::new(18, true));
                                values[607] = Some(ShiftTarget::new(20, true));
                                values[641] = Some(ShiftTarget::new(19, true));
                                values[754] = Some(ShiftTarget::new(25, true));
                                values[755] = Some(ShiftTarget::new(27, true));
                                values[765] = Some(ShiftTarget::new(28, true));
                                values[769] = Some(ShiftTarget::new(85, true));
                                values[770] = Some(ShiftTarget::new(89, true));
                                values[780] = Some(ShiftTarget::new(28, false));
                                values[799] = Some(ShiftTarget::new(5, true));
                                values[814] = Some(ShiftTarget::new(5, false));
                                values[833] = Some(ShiftTarget::new(4, true));
                                values[848] = Some(ShiftTarget::new(4, false));
                                values[953] = Some(ShiftTarget::new(63, true));
                                values[954] = Some(ShiftTarget::new(63, true));
                                values[957] = Some(ShiftTarget::new(63, true));
                                values[960] = Some(ShiftTarget::new(67, true));
                                values[964] = Some(ShiftTarget::new(68, true));
                                values[965] = Some(ShiftTarget::new(69, true));
                                values[966] = Some(ShiftTarget::new(80, true));
                                values[970] = Some(ShiftTarget::new(82, true));
                                values[971] = Some(ShiftTarget::new(83, true));
                                values[972] = Some(ShiftTarget::new(84, true));
                                values[981] = Some(ShiftTarget::new(69, false));
                                values[1023] = Some(ShiftTarget::new(35, true));
                                values[1024] = Some(ShiftTarget::new(37, true));
                                values[1037] = Some(ShiftTarget::new(90, true));
                                values[1052] = Some(ShiftTarget::new(90, false));
                                values[1071] = Some(ShiftTarget::new(5, true));
                                values[1086] = Some(ShiftTarget::new(5, false));
                                values[1105] = Some(ShiftTarget::new(4, true));
                                values[1120] = Some(ShiftTarget::new(4, false));
                                values[1295] = Some(ShiftTarget::new(41, true));
                                values[1296] = Some(ShiftTarget::new(37, true));
                                values[1309] = Some(ShiftTarget::new(42, true));
                                values[1324] = Some(ShiftTarget::new(42, false));
                                values[1343] = Some(ShiftTarget::new(5, true));
                                values[1358] = Some(ShiftTarget::new(5, false));
                                values[1377] = Some(ShiftTarget::new(4, true));
                                values[1392] = Some(ShiftTarget::new(4, false));
                                values[1436] = Some(ShiftTarget::new(56, true));
                                values[1471] = Some(ShiftTarget::new(51, true));
                                values[1485] = Some(ShiftTarget::new(52, true));
                                values[1486] = Some(ShiftTarget::new(54, true));
                                values[1487] = Some(ShiftTarget::new(51, false));
                                values[1506] = Some(ShiftTarget::new(50, true));
                                values[1541] = Some(ShiftTarget::new(46, true));
                                values[1556] = Some(ShiftTarget::new(46, false));
                                values[1557] = Some(ShiftTarget::new(46, false));
                                values[1559] = Some(ShiftTarget::new(46, false));
                                values[1575] = Some(ShiftTarget::new(47, true));
                                values[1590] = Some(ShiftTarget::new(47, false));
                                values[1591] = Some(ShiftTarget::new(47, false));
                                values[1593] = Some(ShiftTarget::new(47, false));
                                values[1609] = Some(ShiftTarget::new(48, true));
                                values[1624] = Some(ShiftTarget::new(48, false));
                                values[1625] = Some(ShiftTarget::new(48, false));
                                values[1627] = Some(ShiftTarget::new(48, false));
                                values[1643] = Some(ShiftTarget::new(49, true));
                                values[1658] = Some(ShiftTarget::new(49, false));
                                values[1659] = Some(ShiftTarget::new(49, false));
                                values[1661] = Some(ShiftTarget::new(49, false));
                                values[1777] = Some(ShiftTarget::new(53, true));
                                values[1793] = Some(ShiftTarget::new(53, false));
                                values[1921] = Some(ShiftTarget::new(59, true));
                                values[1936] = Some(ShiftTarget::new(59, false));
                                values[1955] = Some(ShiftTarget::new(5, true));
                                values[1970] = Some(ShiftTarget::new(5, false));
                                values[1989] = Some(ShiftTarget::new(4, true));
                                values[2004] = Some(ShiftTarget::new(4, false));
                                values[2047] = Some(ShiftTarget::new(61, true));
                                values[2057] = Some(ShiftTarget::new(62, true));
                                values[2072] = Some(ShiftTarget::new(62, false));
                                values[2109] = Some(ShiftTarget::new(92, true));
                                values[2110] = Some(ShiftTarget::new(92, true));
                                values[2113] = Some(ShiftTarget::new(92, true));
                                values[2116] = Some(ShiftTarget::new(67, true));
                                values[2120] = Some(ShiftTarget::new(68, true));
                                values[2121] = Some(ShiftTarget::new(69, true));
                                values[2122] = Some(ShiftTarget::new(80, true));
                                values[2126] = Some(ShiftTarget::new(82, true));
                                values[2127] = Some(ShiftTarget::new(83, true));
                                values[2128] = Some(ShiftTarget::new(84, true));
                                values[2137] = Some(ShiftTarget::new(69, false));
                                values[2159] = Some(ShiftTarget::new(66, true));
                                values[2174] = Some(ShiftTarget::new(66, false));
                                values[2193] = Some(ShiftTarget::new(5, true));
                                values[2208] = Some(ShiftTarget::new(5, false));
                                values[2227] = Some(ShiftTarget::new(4, true));
                                values[2242] = Some(ShiftTarget::new(4, false));
                                values[2376] = Some(ShiftTarget::new(72, false));
                                values[2377] = Some(ShiftTarget::new(72, true));
                                values[2408] = Some(ShiftTarget::new(71, true));
                                values[2409] = Some(ShiftTarget::new(20, true));
                                values[2443] = Some(ShiftTarget::new(19, true));
                                values[2463] = Some(ShiftTarget::new(79, true));
                                values[2480] = Some(ShiftTarget::new(79, false));
                                values[2498] = Some(ShiftTarget::new(74, true));
                                values[2514] = Some(ShiftTarget::new(74, false));
                                values[2544] = Some(ShiftTarget::new(75, true));
                                values[2545] = Some(ShiftTarget::new(20, true));
                                values[2579] = Some(ShiftTarget::new(19, true));
                                values[2600] = Some(ShiftTarget::new(77, true));
                                values[2616] = Some(ShiftTarget::new(77, false));
                                values[2646] = Some(ShiftTarget::new(78, true));
                                values[2647] = Some(ShiftTarget::new(20, true));
                                values[2681] = Some(ShiftTarget::new(19, true));
                                values[2748] = Some(ShiftTarget::new(81, true));
                                values[2749] = Some(ShiftTarget::new(20, true));
                                values[2783] = Some(ShiftTarget::new(19, true));
                                values[2931] = Some(ShiftTarget::new(87, true));
                                values[2941] = Some(ShiftTarget::new(88, true));
                                values[2956] = Some(ShiftTarget::new(88, false));
                                values[2993] = Some(ShiftTarget::new(63, true));
                                values[2994] = Some(ShiftTarget::new(63, true));
                                values[2997] = Some(ShiftTarget::new(63, true));
                                values[3000] = Some(ShiftTarget::new(67, true));
                                values[3004] = Some(ShiftTarget::new(68, true));
                                values[3005] = Some(ShiftTarget::new(69, true));
                                values[3006] = Some(ShiftTarget::new(80, true));
                                values[3010] = Some(ShiftTarget::new(82, true));
                                values[3011] = Some(ShiftTarget::new(83, true));
                                values[3012] = Some(ShiftTarget::new(84, true));
                                values[3021] = Some(ShiftTarget::new(69, false));
                                values[3068] = Some(ShiftTarget::new(56, true));
                                values[3145] = Some(ShiftTarget::new(66, true));
                                values[3160] = Some(ShiftTarget::new(66, false));
                                values[3179] = Some(ShiftTarget::new(5, true));
                                values[3194] = Some(ShiftTarget::new(5, false));
                                values[3213] = Some(ShiftTarget::new(4, true));
                                values[3228] = Some(ShiftTarget::new(4, false));
                                values[3247] = Some(ShiftTarget::new(66, true));
                                values[3262] = Some(ShiftTarget::new(66, false));
                                values[3281] = Some(ShiftTarget::new(5, true));
                                values[3296] = Some(ShiftTarget::new(5, false));
                                values[3315] = Some(ShiftTarget::new(4, true));
                                values[3330] = Some(ShiftTarget::new(4, false));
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
        