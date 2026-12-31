
// ================================User Codes Begin================================

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 31
# of states: 91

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
15: Array -> '[' $sep(Element, ',', +) ']'
16: Element -> WS Value WS
17: String -> '"' Character* '"'
18: Character -> '\\' Escape
19: Character -> [' '-'\u{10ffff}']-'"'-'\\'
20: Escape -> '"'
21: Escape -> '\\'
22: Escape -> '/'
23: Escape -> 'b'
24: Escape -> 'f'
25: Escape -> 'n'
26: Escape -> 'r'
27: Escape -> 't'
28: Escape -> 'u' Hex Hex Hex Hex
29: Hex -> ['0'-'9']
30: Hex -> ['A'-'F']
31: Hex -> ['a'-'f']
32: Number -> Integer ('.', Digits)? Exponent
33: Integer -> ['0'-'9']
34: Integer -> Onenine Digit+
35: Integer -> '-' ['0'-'9']
36: Integer -> '-' Onenine Digit+
37: Onenine -> ['1'-'9']
38: Exponent -> ""
39: Exponent -> 'E' Sign Digit+
40: Exponent -> 'e' Sign Digit+
41: Sign -> ""
42: Sign -> '+'
43: Sign -> '-'
44: WS -> ""
45: WS -> ' ' WS
46: WS -> ['\t', '\n', '\r'] WS
47: "true" -> 't' 'r' 'u' 'e'
48: "false" -> 'f' 'a' 'l' 's' 'e'
49: "null" -> 'n' 'u' 'l' 'l'
50: $sep(Element, ',', +) -> Element
51: $sep(Element, ',', +) -> $sep(Element, ',', +) ',' Element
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
/**Parse `Json` from an iterator of `char` tokens or a `&str`.

`JsonContext::new(data).parse(input)` returns the first successful `(value, userdata)` pair or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `()`
- **User data** `Vec<std::ops::Range<usize>>`
- **Location** `std::ops::Range<usize>`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. If the user data implements `Default`, `default()` also works. `new_in(data, allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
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
/// Call `reset(data)` before reusing the context.
pub type ParseError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::Failure<
    SyntaxError<__RustyLRAllocator>,
>;
#[allow(unused_imports)]
use ::rusty_lr::parser::allocation::PushValue as _;
#[allow(dead_code)]
/**Diagnostics carried by `Failure::Syntax` in [`ParseError`].

At a failing position, `term()` identifies the `char` token or EOF. `location()` borrows the location of type `std::ops::Range<usize>`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr::DefaultReduceActionError`. Each entry in `branch_errors` owns user data of type `Vec<std::ops::Range<usize>>`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    char,
    std::ops::Range<usize>,
    ::rusty_lr::DefaultReduceActionError,
    Vec<std::ops::Range<usize>>,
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
    _ElementSepPlus25,
    _CharacterPlus26,
    _CharacterStar27,
    _TermSet28,
    _TermSet29,
    _TermSet30,
    _DigitPlus31,
    _TermSet32,
    _Group33,
    __Group33Question34,
    _LiteralString35,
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
            NonTerminals::Onenine => "Onenine",
            NonTerminals::Exponent => "Exponent",
            NonTerminals::Sign => "Sign",
            NonTerminals::WS => "WS",
            NonTerminals::_LiteralString22 => "\"true\"",
            NonTerminals::_LiteralString23 => "\"false\"",
            NonTerminals::_LiteralString24 => "\"null\"",
            NonTerminals::_ElementSepPlus25 => "$sep(Element, ',', +)",
            NonTerminals::_CharacterPlus26 => "Character+",
            NonTerminals::_CharacterStar27 => "Character*",
            NonTerminals::_TermSet28 => "[' '-'\\u{10ffff}']-'\"'-'\\\\'",
            NonTerminals::_TermSet29 => "['A'-'F']",
            NonTerminals::_TermSet30 => "['a'-'f']",
            NonTerminals::_DigitPlus31 => "Digit+",
            NonTerminals::_TermSet32 => "['0'-'9']",
            NonTerminals::_Group33 => "('.', Digits)",
            NonTerminals::__Group33Question34 => "('.', Digits)?",
            NonTerminals::_LiteralString35 => "\"\"",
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
            NonTerminals::_ElementSepPlus25 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_CharacterPlus26 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_CharacterStar27 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_TermSet28 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::_TermSet29 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::_TermSet30 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::_DigitPlus31 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TermSet32 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::_Group33 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group33Question34 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_LiteralString35 => {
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
            55usize | 96usize | 97usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            11usize | 37usize | 50usize | 52usize | 54usize | 90usize | 93usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            18usize | 34usize | 35usize | 45usize | 46usize | 53usize | 91usize
            | 94usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                let new_len = data_stack.len() - 2usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            8usize | 9usize | 12usize | 14usize | 15usize | 16usize | 17usize | 32usize
            | 36usize | 39usize | 40usize | 51usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 3usize);
                }
                let new_len = data_stack.len() - 3usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            47usize | 49usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 4usize);
                }
                let new_len = data_stack.len() - 4usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            13usize | 28usize | 48usize => {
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
            50usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108914u32),
            51usize => ::rusty_lr::parser::table::FoldAction::from_packed(50397235u32),
            52usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108916u32),
            53usize => ::rusty_lr::parser::table::FoldAction::from_packed(50331701u32),
            90usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108954u32),
            91usize => ::rusty_lr::parser::table::FoldAction::from_packed(50331739u32),
            _ => ::rusty_lr::parser::table::FoldAction::None,
        }
    }
}
::rusty_lr::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >,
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
            0, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 3, 3, 4, 5, 5, 6, 7, 8, 8, 9, 9, 9, 9, 9, 9,
            9, 9, 9, 10, 10, 10, 11, 12, 12, 12, 12, 13, 14, 14, 14, 15, 15, 15, 16, 16,
            16, 17, 18, 19, 20, 20, 21, 21, 22, 22, 23, 23, 23, 23, 23, 23, 23, 23, 23,
            23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 24,
            24, 25, 25, 25, 25, 25, 26, 26, 27, 27, 28, 29, 29, 30, 31,
        ],
        rule_lengths: &[
            1, 1, 1, 1, 1, 1, 1, 1, 3, 3, 3, 1, 3, 5, 3, 3, 3, 3, 2, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 5, 1, 1, 1, 3, 1, 2, 2, 3, 1, 1, 3, 3, 1, 1, 1, 1, 2, 2, 4, 5, 4, 1, 3,
            1, 2, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 2, 1, 0, 0, 3,
        ],
        shift_term_data: &[
            2147516449, 65536, 98305, 65536, 98305, 65536, 98305, 2147713056, 294918,
            360455, 425993, 491531, 2129934, 524303, 720916, 917531, 1343517, 688142,
            524303, 655374, 655375, 622606, 622607, 753664, 786433, 753664, 786433,
            753664, 786433, 294918, 360455, 425993, 491531, 2129934, 524303, 720916,
            884757, 917531, 1343517, 950272, 983041, 2148499487, 950272, 983041, 950272,
            983041, 1048604, 1114140, 1179660, 1212416, 1245185, 1212416, 1245185,
            1212416, 1245185, 1343517, 1605633, 1605635, 1605636, 1605637, 1605638,
            1605639, 1605640, 1605641, 1605642, 1605643, 1605644, 1605645, 1605646,
            1605647, 1605648, 1605649, 1605650, 1605651, 1605652, 1605653, 1605654,
            1605655, 1605656, 1605657, 1605658, 1605659, 1605660, 1376286, 1572868,
            1572869, 1572870, 1572871, 1572872, 1572873, 1409050, 1572893, 1572894,
            1441797, 1441798, 1441806, 1441807, 1441809, 1441810, 1441811, 1441814,
            1441815, 1474565, 1474566, 1474574, 1474575, 1474577, 1474578, 1474579,
            1474582, 1474583, 1507333, 1507334, 1507342, 1507343, 1507345, 1507346,
            1507347, 1507350, 1507351, 1540101, 1540102, 1540110, 1540111, 1540113,
            1540114, 1540115, 1540118, 1540119, 1671169, 1671171, 1671172, 1671173,
            1671174, 1671175, 1671176, 1671177, 1671178, 1671179, 1671180, 1671181,
            1671182, 1671183, 1671184, 1671185, 1671186, 1671187, 1671188, 1671189,
            1671190, 1671191, 1671192, 1671193, 1671194, 1671195, 1671196, 1376286,
            1736733, 1802240, 1835009, 1802240, 1835009, 1802240, 1835009, 1900560,
            65536, 98305, 294918, 360455, 425993, 491531, 2129934, 524303, 720916,
            917531, 1343517, 2031616, 2064385, 2031616, 2064385, 2031616, 2064385,
            2162701, 655374, 655375, 622606, 622607, 2261010, 2359315, 2293770, 2293771,
            655374, 655375, 622606, 622607, 2392074, 2392075, 655374, 655375, 622606,
            622607, 655374, 655375, 622606, 622607, 2588684, 2686997, 65536, 98305,
            294918, 360455, 425993, 491531, 2129934, 524303, 720916, 917531, 1343517,
            2752540, 1343517, 2818048, 2850817, 2818048, 2850817, 2818048, 2850817,
            2916352, 2949121, 2916352, 2949121, 2916352, 2949121,
        ],
        shift_term_offsets: &[
            0, 1, 3, 5, 7, 7, 7, 8, 8, 17, 17, 17, 17, 17, 17, 17, 19, 19, 21, 23, 23,
            23, 23, 25, 27, 29, 29, 39, 39, 42, 44, 46, 47, 47, 48, 48, 49, 51, 53, 55,
            55, 56, 84, 93, 102, 111, 120, 129, 129, 129, 129, 157, 157, 158, 158, 160,
            162, 164, 165, 167, 167, 176, 178, 180, 182, 182, 183, 185, 187, 189, 191,
            193, 195, 197, 199, 201, 201, 203, 205, 207, 209, 209, 218, 218, 220, 220,
            222, 224, 226, 228, 230, 232,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2147680256, 196614, 2147745808, 262174, 2147647504, 163870, 2147614736,
            131102, 2150367233, 2883586, 2883589, 2883591, 2883595, 2149613580,
            2149974029, 2883601, 2883602, 2883603, 2129947, 2148040717, 2148171803,
            2148073498, 2148139035, 2148106267, 2148302854, 2148335632, 2150039572,
            851998, 2147647504, 163870, 2147614736, 131102, 2149482497, 1998850, 1998853,
            1998855, 1998859, 2149613580, 2149974029, 1998865, 1998866, 1998867, 2129947,
            2148564995, 2148630532, 2150203408, 2719774, 2147647504, 163870, 2147614736,
            131102, 2148761603, 2148630532, 2148794384, 1310750, 2147647504, 163870,
            2147614736, 131102, 2149253127, 2149089288, 2149122069, 2149187606, 1605655,
            2149056521, 2148925450, 1441816, 1441817, 1441819, 2148958218, 1474584,
            1474585, 1474587, 2148990986, 1507352, 1507353, 1507355, 2149023754, 1540120,
            1540121, 1540123, 2149154824, 1671191, 2149351440, 1867806, 2147647504,
            163870, 2147614736, 131102, 2149416966, 2149449744, 1966110, 2150268929,
            2785282, 2785285, 2785287, 2785291, 2149613580, 2149974029, 2785297, 2785298,
            2785299, 2129947, 2149580816, 2097182, 2147647504, 163870, 2147614736,
            131102, 2228252, 2149711901, 2149679130, 2148139035, 2148106267, 2149941262,
            2457630, 2149777423, 2293790, 2149810202, 2148139035, 2148106267, 2149875727,
            2392094, 2149908506, 2148139035, 2148106267, 2150006810, 2148139035,
            2148106267, 2150105094, 2150137872, 2654238, 2149482497, 1998850, 1998853,
            1998855, 1998859, 2149613580, 2149974029, 1998865, 1998866, 1998867, 2129947,
            2149253127, 2149580816, 2097182, 2147647504, 163870, 2147614736, 131102,
            2149580816, 2097182, 2147647504, 163870, 2147614736, 131102,
        ],
        shift_nonterm_offsets: &[
            0, 0, 4, 6, 8, 8, 8, 8, 8, 19, 19, 19, 19, 19, 19, 19, 21, 21, 23, 24, 24,
            24, 24, 28, 30, 32, 32, 43, 43, 47, 49, 51, 51, 51, 51, 51, 51, 55, 57, 59,
            59, 60, 64, 65, 69, 73, 77, 81, 81, 81, 81, 83, 83, 83, 83, 85, 87, 89, 89,
            92, 92, 103, 105, 107, 109, 109, 111, 113, 114, 116, 118, 120, 121, 123, 125,
            126, 126, 128, 129, 129, 132, 132, 143, 143, 144, 144, 146, 148, 150, 152,
            154, 156,
        ],
        reduce_data: &[
            6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1, 97, 27,
            1, 97, 29, 1, 97, 6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1,
            97, 20, 1, 97, 27, 1, 97, 29, 1, 97, 6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97,
            14, 1, 97, 15, 1, 97, 20, 1, 97, 27, 1, 97, 29, 1, 97, 6, 1, 45, 7, 1, 45, 9,
            1, 45, 11, 1, 45, 12, 1, 45, 14, 1, 45, 15, 1, 45, 16, 1, 45, 20, 1, 45, 21,
            1, 45, 27, 1, 45, 28, 1, 45, 29, 1, 45, 32, 1, 45, 6, 1, 46, 7, 1, 46, 9, 1,
            46, 11, 1, 46, 12, 1, 46, 14, 1, 46, 15, 1, 46, 16, 1, 46, 20, 1, 46, 21, 1,
            46, 27, 1, 46, 28, 1, 46, 29, 1, 46, 32, 1, 46, 0, 1, 48, 1, 1, 48, 12, 1,
            48, 21, 1, 48, 28, 1, 48, 32, 1, 48, 0, 1, 49, 1, 1, 49, 12, 1, 49, 21, 1,
            49, 28, 1, 49, 32, 1, 49, 0, 1, 47, 1, 1, 47, 12, 1, 47, 21, 1, 47, 28, 1,
            47, 32, 1, 47, 0, 1, 93, 1, 1, 93, 12, 1, 93, 13, 1, 93, 14, 1, 37, 15, 1,
            37, 18, 1, 93, 19, 1, 93, 21, 1, 93, 28, 1, 93, 32, 1, 93, 0, 1, 36, 1, 1,
            36, 12, 1, 36, 13, 1, 36, 18, 1, 36, 19, 1, 36, 21, 1, 36, 28, 1, 36, 32, 1,
            36, 0, 1, 91, 1, 1, 91, 12, 1, 91, 13, 1, 91, 14, 1, 91, 15, 1, 91, 18, 1,
            91, 19, 1, 91, 21, 1, 91, 28, 1, 91, 32, 1, 91, 0, 1, 90, 1, 1, 90, 12, 1,
            90, 13, 1, 90, 14, 1, 90, 15, 1, 90, 18, 1, 90, 19, 1, 90, 21, 1, 90, 28, 1,
            90, 32, 1, 90, 0, 1, 35, 1, 1, 35, 12, 1, 35, 13, 1, 35, 18, 1, 35, 19, 1,
            35, 21, 1, 35, 28, 1, 35, 32, 1, 35, 6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97,
            14, 1, 97, 15, 1, 97, 20, 1, 97, 21, 1, 97, 27, 1, 97, 29, 1, 97, 6, 1, 97,
            7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1, 97, 21, 1, 97,
            27, 1, 97, 29, 1, 97, 6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15,
            1, 97, 20, 1, 97, 21, 1, 97, 27, 1, 97, 29, 1, 97, 12, 1, 50, 21, 1, 50, 0,
            1, 14, 1, 1, 14, 12, 1, 14, 21, 1, 14, 28, 1, 14, 32, 1, 14, 28, 1, 97, 29,
            1, 97, 28, 1, 97, 29, 1, 97, 28, 1, 97, 29, 1, 97, 0, 1, 10, 1, 1, 10, 12, 1,
            10, 21, 1, 10, 28, 1, 10, 32, 1, 10, 0, 1, 9, 1, 1, 9, 12, 1, 9, 21, 1, 9,
            28, 1, 9, 32, 1, 9, 28, 1, 11, 29, 1, 97, 29, 1, 97, 29, 1, 97, 28, 1, 12,
            29, 1, 55, 1, 1, 28, 3, 1, 28, 4, 1, 28, 5, 1, 28, 6, 1, 28, 7, 1, 28, 8, 1,
            28, 9, 1, 28, 10, 1, 28, 11, 1, 28, 12, 1, 28, 13, 1, 28, 14, 1, 28, 15, 1,
            28, 16, 1, 28, 17, 1, 28, 18, 1, 28, 19, 1, 28, 20, 1, 28, 21, 1, 28, 22, 1,
            28, 23, 1, 28, 24, 1, 28, 25, 1, 28, 26, 1, 28, 27, 1, 28, 28, 1, 28, 29, 1,
            28, 30, 1, 28, 1, 1, 18, 3, 1, 18, 4, 1, 18, 5, 1, 18, 6, 1, 18, 7, 1, 18, 8,
            1, 18, 9, 1, 18, 10, 1, 18, 11, 1, 18, 12, 1, 18, 13, 1, 18, 14, 1, 18, 15,
            1, 18, 16, 1, 18, 17, 1, 18, 18, 1, 18, 19, 1, 18, 20, 1, 18, 21, 1, 18, 22,
            1, 18, 23, 1, 18, 24, 1, 18, 25, 1, 18, 26, 1, 18, 27, 1, 18, 28, 1, 18, 29,
            1, 18, 30, 1, 18, 1, 1, 52, 3, 1, 52, 4, 1, 52, 5, 1, 52, 6, 1, 52, 7, 1, 52,
            8, 1, 52, 9, 1, 52, 10, 1, 52, 11, 1, 52, 12, 1, 52, 13, 1, 52, 14, 1, 52,
            15, 1, 52, 16, 1, 52, 17, 1, 52, 18, 1, 52, 19, 1, 52, 20, 1, 52, 21, 1, 52,
            22, 1, 52, 23, 1, 52, 24, 1, 52, 25, 1, 52, 26, 1, 52, 27, 1, 52, 28, 1, 52,
            29, 1, 52, 30, 1, 52, 29, 1, 54, 1, 1, 53, 3, 1, 53, 4, 1, 53, 5, 1, 53, 6,
            1, 53, 7, 1, 53, 8, 1, 53, 9, 1, 53, 10, 1, 53, 11, 1, 53, 12, 1, 53, 13, 1,
            53, 14, 1, 53, 15, 1, 53, 16, 1, 53, 17, 1, 53, 18, 1, 53, 19, 1, 53, 20, 1,
            53, 21, 1, 53, 22, 1, 53, 23, 1, 53, 24, 1, 53, 25, 1, 53, 26, 1, 53, 27, 1,
            53, 28, 1, 53, 29, 1, 53, 30, 1, 53, 0, 1, 17, 1, 1, 17, 12, 1, 17, 16, 1,
            17, 21, 1, 17, 28, 1, 17, 32, 1, 17, 16, 1, 97, 16, 1, 97, 16, 1, 97, 6, 1,
            97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1, 97, 27, 1,
            97, 29, 1, 97, 12, 1, 13, 28, 1, 13, 12, 1, 97, 21, 1, 97, 12, 1, 97, 21, 1,
            97, 12, 1, 97, 21, 1, 97, 12, 1, 16, 21, 1, 16, 28, 1, 16, 32, 1, 16, 0, 1,
            96, 1, 1, 96, 12, 1, 96, 18, 1, 96, 19, 1, 96, 21, 1, 96, 28, 1, 96, 32, 1,
            96, 0, 1, 94, 1, 1, 94, 12, 1, 94, 18, 1, 94, 19, 1, 94, 21, 1, 94, 28, 1,
            94, 32, 1, 94, 0, 1, 97, 1, 1, 97, 12, 1, 97, 21, 1, 97, 28, 1, 97, 32, 1,
            97, 14, 1, 97, 15, 1, 97, 0, 1, 39, 1, 1, 39, 12, 1, 39, 21, 1, 39, 28, 1,
            39, 32, 1, 39, 14, 1, 97, 15, 1, 97, 0, 1, 40, 1, 1, 40, 12, 1, 40, 21, 1,
            40, 28, 1, 40, 32, 1, 40, 0, 1, 32, 1, 1, 32, 12, 1, 32, 21, 1, 32, 28, 1,
            32, 32, 1, 32, 0, 1, 34, 1, 1, 34, 12, 1, 34, 13, 1, 34, 18, 1, 34, 19, 1,
            34, 21, 1, 34, 28, 1, 34, 32, 1, 34, 6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97,
            14, 1, 97, 15, 1, 97, 20, 1, 97, 27, 1, 97, 29, 1, 97, 12, 1, 51, 21, 1, 51,
            0, 1, 15, 1, 1, 15, 12, 1, 15, 21, 1, 15, 28, 1, 15, 32, 1, 15, 0, 1, 8, 1,
            1, 8, 12, 1, 8, 21, 1, 8, 28, 1, 8, 32, 1, 8, 12, 1, 97, 28, 1, 97, 12, 1,
            97, 28, 1, 97, 12, 1, 97, 28, 1, 97, 32, 1, 97, 32, 1, 97, 32, 1, 97,
        ],
        reduce_offsets: &[
            0, 0, 27, 54, 81, 123, 165, 165, 165, 165, 165, 183, 183, 201, 201, 219, 219,
            252, 252, 279, 312, 345, 372, 402, 432, 462, 468, 468, 486, 492, 498, 504,
            504, 522, 522, 540, 543, 546, 549, 552, 555, 555, 558, 558, 558, 558, 558,
            558, 645, 732, 819, 822, 909, 909, 930, 933, 936, 939, 939, 966, 972, 972,
            978, 984, 990, 1002, 1026, 1026, 1050, 1068, 1074, 1074, 1092, 1098, 1098,
            1116, 1134, 1134, 1161, 1161, 1188, 1194, 1194, 1212, 1212, 1230, 1236, 1242,
            1248, 1251, 1254, 1257,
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
        static ACTIONS: [u32; 3094usize] = Parser::__ROWS.actions::<3094usize>(34usize);
        static GOTOS: [u16; 2912usize] = Parser::__ROWS.gotos::<2912usize>(32usize);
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
            let mut states = [StaticState::Ordinary; 91usize];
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
                                let mut values = [const { None }; 3094usize];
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
                                values[142] = Some(TermAction::Reduce(45));
                                values[143] = Some(TermAction::Reduce(45));
                                values[145] = Some(TermAction::Reduce(45));
                                values[147] = Some(TermAction::Reduce(45));
                                values[148] = Some(TermAction::Reduce(45));
                                values[150] = Some(TermAction::Reduce(45));
                                values[151] = Some(TermAction::Reduce(45));
                                values[152] = Some(TermAction::Reduce(45));
                                values[156] = Some(TermAction::Reduce(45));
                                values[157] = Some(TermAction::Reduce(45));
                                values[163] = Some(TermAction::Reduce(45));
                                values[164] = Some(TermAction::Reduce(45));
                                values[165] = Some(TermAction::Reduce(45));
                                values[168] = Some(TermAction::Reduce(45));
                                values[176] = Some(TermAction::Reduce(46));
                                values[177] = Some(TermAction::Reduce(46));
                                values[179] = Some(TermAction::Reduce(46));
                                values[181] = Some(TermAction::Reduce(46));
                                values[182] = Some(TermAction::Reduce(46));
                                values[184] = Some(TermAction::Reduce(46));
                                values[185] = Some(TermAction::Reduce(46));
                                values[186] = Some(TermAction::Reduce(46));
                                values[190] = Some(TermAction::Reduce(46));
                                values[191] = Some(TermAction::Reduce(46));
                                values[197] = Some(TermAction::Reduce(46));
                                values[198] = Some(TermAction::Reduce(46));
                                values[199] = Some(TermAction::Reduce(46));
                                values[202] = Some(TermAction::Reduce(46));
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
                                    TermAction::Shift(ShiftTarget::new(65, false)),
                                );
                                values[287] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[292] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[299] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, false)),
                                );
                                values[301] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[340] = Some(TermAction::Reduce(48));
                                values[341] = Some(TermAction::Reduce(48));
                                values[352] = Some(TermAction::Reduce(48));
                                values[361] = Some(TermAction::Reduce(48));
                                values[368] = Some(TermAction::Reduce(48));
                                values[372] = Some(TermAction::Reduce(48));
                                values[408] = Some(TermAction::Reduce(49));
                                values[409] = Some(TermAction::Reduce(49));
                                values[420] = Some(TermAction::Reduce(49));
                                values[429] = Some(TermAction::Reduce(49));
                                values[436] = Some(TermAction::Reduce(49));
                                values[440] = Some(TermAction::Reduce(49));
                                values[476] = Some(TermAction::Reduce(47));
                                values[477] = Some(TermAction::Reduce(47));
                                values[488] = Some(TermAction::Reduce(47));
                                values[497] = Some(TermAction::Reduce(47));
                                values[504] = Some(TermAction::Reduce(47));
                                values[508] = Some(TermAction::Reduce(47));
                                values[524] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[525] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[544] = Some(TermAction::Reduce(93));
                                values[545] = Some(TermAction::Reduce(93));
                                values[556] = Some(TermAction::Reduce(93));
                                values[557] = Some(TermAction::Reduce(93));
                                values[558] = Some(TermAction::Reduce(37));
                                values[559] = Some(TermAction::Reduce(37));
                                values[562] = Some(TermAction::Reduce(93));
                                values[563] = Some(TermAction::Reduce(93));
                                values[565] = Some(TermAction::Reduce(93));
                                values[572] = Some(TermAction::Reduce(93));
                                values[576] = Some(TermAction::Reduce(93));
                                values[592] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[593] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[612] = Some(TermAction::Reduce(36));
                                values[613] = Some(TermAction::Reduce(36));
                                values[624] = Some(TermAction::Reduce(36));
                                values[625] = Some(TermAction::Reduce(36));
                                values[626] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[627] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[630] = Some(TermAction::Reduce(36));
                                values[631] = Some(TermAction::Reduce(36));
                                values[633] = Some(TermAction::Reduce(36));
                                values[640] = Some(TermAction::Reduce(36));
                                values[644] = Some(TermAction::Reduce(36));
                                values[646] = Some(TermAction::Reduce(91));
                                values[647] = Some(TermAction::Reduce(91));
                                values[658] = Some(TermAction::Reduce(91));
                                values[659] = Some(TermAction::Reduce(91));
                                values[660] = Some(TermAction::Reduce(91));
                                values[661] = Some(TermAction::Reduce(91));
                                values[664] = Some(TermAction::Reduce(91));
                                values[665] = Some(TermAction::Reduce(91));
                                values[667] = Some(TermAction::Reduce(91));
                                values[674] = Some(TermAction::Reduce(91));
                                values[678] = Some(TermAction::Reduce(91));
                                values[680] = Some(TermAction::Reduce(90));
                                values[681] = Some(TermAction::Reduce(90));
                                values[692] = Some(TermAction::Reduce(90));
                                values[693] = Some(TermAction::Reduce(90));
                                values[694] = Some(TermAction::Reduce(90));
                                values[695] = Some(TermAction::Reduce(90));
                                values[698] = Some(TermAction::Reduce(90));
                                values[699] = Some(TermAction::Reduce(90));
                                values[701] = Some(TermAction::Reduce(90));
                                values[708] = Some(TermAction::Reduce(90));
                                values[712] = Some(TermAction::Reduce(90));
                                values[714] = Some(TermAction::Reduce(35));
                                values[715] = Some(TermAction::Reduce(35));
                                values[726] = Some(TermAction::Reduce(35));
                                values[727] = Some(TermAction::Reduce(35));
                                values[732] = Some(TermAction::Reduce(35));
                                values[733] = Some(TermAction::Reduce(35));
                                values[735] = Some(TermAction::Reduce(35));
                                values[742] = Some(TermAction::Reduce(35));
                                values[746] = Some(TermAction::Reduce(35));
                                values[748] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[749] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, false)),
                                );
                                values[754] = Some(TermAction::Reduce(97));
                                values[755] = Some(TermAction::Reduce(97));
                                values[757] = Some(TermAction::Reduce(97));
                                values[759] = Some(TermAction::Reduce(97));
                                values[762] = Some(TermAction::Reduce(97));
                                values[763] = Some(TermAction::Reduce(97));
                                values[768] = Some(TermAction::Reduce(97));
                                values[769] = Some(TermAction::Reduce(97));
                                values[775] = Some(TermAction::Reduce(97));
                                values[777] = Some(TermAction::Reduce(97));
                                values[782] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[783] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, false)),
                                );
                                values[788] = Some(TermAction::Reduce(97));
                                values[789] = Some(TermAction::Reduce(97));
                                values[791] = Some(TermAction::Reduce(97));
                                values[793] = Some(TermAction::Reduce(97));
                                values[796] = Some(TermAction::Reduce(97));
                                values[797] = Some(TermAction::Reduce(97));
                                values[802] = Some(TermAction::Reduce(97));
                                values[803] = Some(TermAction::Reduce(97));
                                values[809] = Some(TermAction::Reduce(97));
                                values[811] = Some(TermAction::Reduce(97));
                                values[816] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[817] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, false)),
                                );
                                values[822] = Some(TermAction::Reduce(97));
                                values[823] = Some(TermAction::Reduce(97));
                                values[825] = Some(TermAction::Reduce(97));
                                values[827] = Some(TermAction::Reduce(97));
                                values[830] = Some(TermAction::Reduce(97));
                                values[831] = Some(TermAction::Reduce(97));
                                values[836] = Some(TermAction::Reduce(97));
                                values[837] = Some(TermAction::Reduce(97));
                                values[843] = Some(TermAction::Reduce(97));
                                values[845] = Some(TermAction::Reduce(97));
                                values[862] = Some(TermAction::Reduce(50));
                                values[871] = Some(TermAction::Reduce(50));
                                values[890] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[891] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[893] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[895] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[898] = Some(
                                    TermAction::Shift(ShiftTarget::new(65, false)),
                                );
                                values[899] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[904] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[905] = Some(
                                    TermAction::Shift(ShiftTarget::new(27, false)),
                                );
                                values[911] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, false)),
                                );
                                values[913] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[918] = Some(TermAction::Reduce(14));
                                values[919] = Some(TermAction::Reduce(14));
                                values[930] = Some(TermAction::Reduce(14));
                                values[939] = Some(TermAction::Reduce(14));
                                values[946] = Some(TermAction::Reduce(14));
                                values[950] = Some(TermAction::Reduce(14));
                                values[952] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, false)),
                                );
                                values[953] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[980] = Some(TermAction::Reduce(97));
                                values[981] = Some(TermAction::Reduce(97));
                                values[983] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, true)),
                                );
                                values[986] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, false)),
                                );
                                values[987] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[1014] = Some(TermAction::Reduce(97));
                                values[1015] = Some(TermAction::Reduce(97));
                                values[1020] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, false)),
                                );
                                values[1021] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[1048] = Some(TermAction::Reduce(97));
                                values[1049] = Some(TermAction::Reduce(97));
                                values[1082] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, false)),
                                );
                                values[1088] = Some(TermAction::Reduce(10));
                                values[1089] = Some(TermAction::Reduce(10));
                                values[1100] = Some(TermAction::Reduce(10));
                                values[1109] = Some(TermAction::Reduce(10));
                                values[1116] = Some(TermAction::Reduce(10));
                                values[1120] = Some(TermAction::Reduce(10));
                                values[1150] = Some(
                                    TermAction::Shift(ShiftTarget::new(34, false)),
                                );
                                values[1156] = Some(TermAction::Reduce(9));
                                values[1157] = Some(TermAction::Reduce(9));
                                values[1168] = Some(TermAction::Reduce(9));
                                values[1177] = Some(TermAction::Reduce(9));
                                values[1184] = Some(TermAction::Reduce(9));
                                values[1188] = Some(TermAction::Reduce(9));
                                values[1202] = Some(
                                    TermAction::Shift(ShiftTarget::new(36, false)),
                                );
                                values[1218] = Some(TermAction::Reduce(11));
                                values[1224] = Some(
                                    TermAction::Shift(ShiftTarget::new(37, false)),
                                );
                                values[1225] = Some(
                                    TermAction::Shift(ShiftTarget::new(38, false)),
                                );
                                values[1253] = Some(TermAction::Reduce(97));
                                values[1258] = Some(
                                    TermAction::Shift(ShiftTarget::new(37, false)),
                                );
                                values[1259] = Some(
                                    TermAction::Shift(ShiftTarget::new(38, false)),
                                );
                                values[1287] = Some(TermAction::Reduce(97));
                                values[1292] = Some(
                                    TermAction::Shift(ShiftTarget::new(37, false)),
                                );
                                values[1293] = Some(
                                    TermAction::Shift(ShiftTarget::new(38, false)),
                                );
                                values[1321] = Some(TermAction::Reduce(97));
                                values[1354] = Some(TermAction::Reduce(12));
                                values[1389] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[1395] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1397] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1398] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1399] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1400] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1401] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1402] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1403] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1404] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1405] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1406] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1407] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1408] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1409] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1410] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1411] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1412] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1413] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1414] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1415] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1416] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1417] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1418] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1419] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1420] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1421] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1422] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1423] = Some(TermAction::Reduce(55));
                                values[1424] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, false)),
                                );
                                values[1432] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1433] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1434] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1435] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1436] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1437] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1454] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
                                values[1457] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1458] = Some(
                                    TermAction::Shift(ShiftTarget::new(48, false)),
                                );
                                values[1467] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1468] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1476] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1477] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1479] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1480] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1481] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1484] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1485] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1501] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1502] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1510] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1511] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1513] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1514] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1515] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1518] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
                                );
                                values[1519] = Some(
                                    TermAction::Shift(ShiftTarget::new(45, false)),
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
                                values[1599] = Some(TermAction::Reduce(28));
                                values[1601] = Some(TermAction::Reduce(28));
                                values[1602] = Some(TermAction::Reduce(28));
                                values[1603] = Some(TermAction::Reduce(28));
                                values[1604] = Some(TermAction::Reduce(28));
                                values[1605] = Some(TermAction::Reduce(28));
                                values[1606] = Some(TermAction::Reduce(28));
                                values[1607] = Some(TermAction::Reduce(28));
                                values[1608] = Some(TermAction::Reduce(28));
                                values[1609] = Some(TermAction::Reduce(28));
                                values[1610] = Some(TermAction::Reduce(28));
                                values[1611] = Some(TermAction::Reduce(28));
                                values[1612] = Some(TermAction::Reduce(28));
                                values[1613] = Some(TermAction::Reduce(28));
                                values[1614] = Some(TermAction::Reduce(28));
                                values[1615] = Some(TermAction::Reduce(28));
                                values[1616] = Some(TermAction::Reduce(28));
                                values[1617] = Some(TermAction::Reduce(28));
                                values[1618] = Some(TermAction::Reduce(28));
                                values[1619] = Some(TermAction::Reduce(28));
                                values[1620] = Some(TermAction::Reduce(28));
                                values[1621] = Some(TermAction::Reduce(28));
                                values[1622] = Some(TermAction::Reduce(28));
                                values[1623] = Some(TermAction::Reduce(28));
                                values[1624] = Some(TermAction::Reduce(28));
                                values[1625] = Some(TermAction::Reduce(28));
                                values[1626] = Some(TermAction::Reduce(28));
                                values[1627] = Some(TermAction::Reduce(28));
                                values[1628] = Some(TermAction::Reduce(28));
                                values[1633] = Some(TermAction::Reduce(18));
                                values[1635] = Some(TermAction::Reduce(18));
                                values[1636] = Some(TermAction::Reduce(18));
                                values[1637] = Some(TermAction::Reduce(18));
                                values[1638] = Some(TermAction::Reduce(18));
                                values[1639] = Some(TermAction::Reduce(18));
                                values[1640] = Some(TermAction::Reduce(18));
                                values[1641] = Some(TermAction::Reduce(18));
                                values[1642] = Some(TermAction::Reduce(18));
                                values[1643] = Some(TermAction::Reduce(18));
                                values[1644] = Some(TermAction::Reduce(18));
                                values[1645] = Some(TermAction::Reduce(18));
                                values[1646] = Some(TermAction::Reduce(18));
                                values[1647] = Some(TermAction::Reduce(18));
                                values[1648] = Some(TermAction::Reduce(18));
                                values[1649] = Some(TermAction::Reduce(18));
                                values[1650] = Some(TermAction::Reduce(18));
                                values[1651] = Some(TermAction::Reduce(18));
                                values[1652] = Some(TermAction::Reduce(18));
                                values[1653] = Some(TermAction::Reduce(18));
                                values[1654] = Some(TermAction::Reduce(18));
                                values[1655] = Some(TermAction::Reduce(18));
                                values[1656] = Some(TermAction::Reduce(18));
                                values[1657] = Some(TermAction::Reduce(18));
                                values[1658] = Some(TermAction::Reduce(18));
                                values[1659] = Some(TermAction::Reduce(18));
                                values[1660] = Some(TermAction::Reduce(18));
                                values[1661] = Some(TermAction::Reduce(18));
                                values[1662] = Some(TermAction::Reduce(18));
                                values[1667] = Some(TermAction::Reduce(52));
                                values[1669] = Some(TermAction::Reduce(52));
                                values[1670] = Some(TermAction::Reduce(52));
                                values[1671] = Some(TermAction::Reduce(52));
                                values[1672] = Some(TermAction::Reduce(52));
                                values[1673] = Some(TermAction::Reduce(52));
                                values[1674] = Some(TermAction::Reduce(52));
                                values[1675] = Some(TermAction::Reduce(52));
                                values[1676] = Some(TermAction::Reduce(52));
                                values[1677] = Some(TermAction::Reduce(52));
                                values[1678] = Some(TermAction::Reduce(52));
                                values[1679] = Some(TermAction::Reduce(52));
                                values[1680] = Some(TermAction::Reduce(52));
                                values[1681] = Some(TermAction::Reduce(52));
                                values[1682] = Some(TermAction::Reduce(52));
                                values[1683] = Some(TermAction::Reduce(52));
                                values[1684] = Some(TermAction::Reduce(52));
                                values[1685] = Some(TermAction::Reduce(52));
                                values[1686] = Some(TermAction::Reduce(52));
                                values[1687] = Some(TermAction::Reduce(52));
                                values[1688] = Some(TermAction::Reduce(52));
                                values[1689] = Some(TermAction::Reduce(52));
                                values[1690] = Some(TermAction::Reduce(52));
                                values[1691] = Some(TermAction::Reduce(52));
                                values[1692] = Some(TermAction::Reduce(52));
                                values[1693] = Some(TermAction::Reduce(52));
                                values[1694] = Some(TermAction::Reduce(52));
                                values[1695] = Some(TermAction::Reduce(52));
                                values[1696] = Some(TermAction::Reduce(52));
                                values[1701] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1703] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1704] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1705] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1706] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1707] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1708] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1709] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1710] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1711] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1712] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1713] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1714] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1715] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1716] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1717] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1718] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1719] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1720] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1721] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1722] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1723] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1724] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1725] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1726] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1727] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1728] = Some(
                                    TermAction::Shift(ShiftTarget::new(51, false)),
                                );
                                values[1729] = Some(TermAction::Reduce(54));
                                values[1730] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, false)),
                                );
                                values[1735] = Some(TermAction::Reduce(53));
                                values[1737] = Some(TermAction::Reduce(53));
                                values[1738] = Some(TermAction::Reduce(53));
                                values[1739] = Some(TermAction::Reduce(53));
                                values[1740] = Some(TermAction::Reduce(53));
                                values[1741] = Some(TermAction::Reduce(53));
                                values[1742] = Some(TermAction::Reduce(53));
                                values[1743] = Some(TermAction::Reduce(53));
                                values[1744] = Some(TermAction::Reduce(53));
                                values[1745] = Some(TermAction::Reduce(53));
                                values[1746] = Some(TermAction::Reduce(53));
                                values[1747] = Some(TermAction::Reduce(53));
                                values[1748] = Some(TermAction::Reduce(53));
                                values[1749] = Some(TermAction::Reduce(53));
                                values[1750] = Some(TermAction::Reduce(53));
                                values[1751] = Some(TermAction::Reduce(53));
                                values[1752] = Some(TermAction::Reduce(53));
                                values[1753] = Some(TermAction::Reduce(53));
                                values[1754] = Some(TermAction::Reduce(53));
                                values[1755] = Some(TermAction::Reduce(53));
                                values[1756] = Some(TermAction::Reduce(53));
                                values[1757] = Some(TermAction::Reduce(53));
                                values[1758] = Some(TermAction::Reduce(53));
                                values[1759] = Some(TermAction::Reduce(53));
                                values[1760] = Some(TermAction::Reduce(53));
                                values[1761] = Some(TermAction::Reduce(53));
                                values[1762] = Some(TermAction::Reduce(53));
                                values[1763] = Some(TermAction::Reduce(53));
                                values[1764] = Some(TermAction::Reduce(53));
                                values[1797] = Some(
                                    TermAction::Shift(ShiftTarget::new(53, false)),
                                );
                                values[1802] = Some(TermAction::Reduce(17));
                                values[1803] = Some(TermAction::Reduce(17));
                                values[1814] = Some(TermAction::Reduce(17));
                                values[1818] = Some(TermAction::Reduce(17));
                                values[1823] = Some(TermAction::Reduce(17));
                                values[1830] = Some(TermAction::Reduce(17));
                                values[1834] = Some(TermAction::Reduce(17));
                                values[1836] = Some(
                                    TermAction::Shift(ShiftTarget::new(55, false)),
                                );
                                values[1837] = Some(
                                    TermAction::Shift(ShiftTarget::new(56, false)),
                                );
                                values[1852] = Some(TermAction::Reduce(97));
                                values[1870] = Some(
                                    TermAction::Shift(ShiftTarget::new(55, false)),
                                );
                                values[1871] = Some(
                                    TermAction::Shift(ShiftTarget::new(56, false)),
                                );
                                values[1886] = Some(TermAction::Reduce(97));
                                values[1904] = Some(
                                    TermAction::Shift(ShiftTarget::new(55, false)),
                                );
                                values[1905] = Some(
                                    TermAction::Shift(ShiftTarget::new(56, false)),
                                );
                                values[1920] = Some(TermAction::Reduce(97));
                                values[1954] = Some(
                                    TermAction::Shift(ShiftTarget::new(58, false)),
                                );
                                values[1972] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[1973] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[1978] = Some(TermAction::Reduce(97));
                                values[1979] = Some(TermAction::Reduce(97));
                                values[1981] = Some(TermAction::Reduce(97));
                                values[1983] = Some(TermAction::Reduce(97));
                                values[1986] = Some(TermAction::Reduce(97));
                                values[1987] = Some(TermAction::Reduce(97));
                                values[1992] = Some(TermAction::Reduce(97));
                                values[1999] = Some(TermAction::Reduce(97));
                                values[2001] = Some(TermAction::Reduce(97));
                                values[2018] = Some(TermAction::Reduce(13));
                                values[2034] = Some(TermAction::Reduce(13));
                                values[2046] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2047] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[2049] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[2051] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[2054] = Some(
                                    TermAction::Shift(ShiftTarget::new(65, false)),
                                );
                                values[2055] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[2060] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[2067] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, false)),
                                );
                                values[2069] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[2074] = Some(
                                    TermAction::Shift(ShiftTarget::new(62, false)),
                                );
                                values[2075] = Some(
                                    TermAction::Shift(ShiftTarget::new(63, false)),
                                );
                                values[2086] = Some(TermAction::Reduce(97));
                                values[2095] = Some(TermAction::Reduce(97));
                                values[2108] = Some(
                                    TermAction::Shift(ShiftTarget::new(62, false)),
                                );
                                values[2109] = Some(
                                    TermAction::Shift(ShiftTarget::new(63, false)),
                                );
                                values[2120] = Some(TermAction::Reduce(97));
                                values[2129] = Some(TermAction::Reduce(97));
                                values[2142] = Some(
                                    TermAction::Shift(ShiftTarget::new(62, false)),
                                );
                                values[2143] = Some(
                                    TermAction::Shift(ShiftTarget::new(63, false)),
                                );
                                values[2154] = Some(TermAction::Reduce(97));
                                values[2163] = Some(TermAction::Reduce(97));
                                values[2188] = Some(TermAction::Reduce(16));
                                values[2197] = Some(TermAction::Reduce(16));
                                values[2204] = Some(TermAction::Reduce(16));
                                values[2208] = Some(TermAction::Reduce(16));
                                values[2210] = Some(TermAction::Reduce(96));
                                values[2211] = Some(TermAction::Reduce(96));
                                values[2222] = Some(TermAction::Reduce(96));
                                values[2223] = Some(
                                    TermAction::Shift(ShiftTarget::new(66, false)),
                                );
                                values[2228] = Some(TermAction::Reduce(96));
                                values[2229] = Some(TermAction::Reduce(96));
                                values[2231] = Some(TermAction::Reduce(96));
                                values[2238] = Some(TermAction::Reduce(96));
                                values[2242] = Some(TermAction::Reduce(96));
                                values[2258] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2259] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2278] = Some(TermAction::Reduce(94));
                                values[2279] = Some(TermAction::Reduce(94));
                                values[2290] = Some(TermAction::Reduce(94));
                                values[2292] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2293] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2296] = Some(TermAction::Reduce(94));
                                values[2297] = Some(TermAction::Reduce(94));
                                values[2299] = Some(TermAction::Reduce(94));
                                values[2306] = Some(TermAction::Reduce(94));
                                values[2310] = Some(TermAction::Reduce(94));
                                values[2312] = Some(TermAction::Reduce(97));
                                values[2313] = Some(TermAction::Reduce(97));
                                values[2324] = Some(TermAction::Reduce(97));
                                values[2330] = Some(
                                    TermAction::Shift(ShiftTarget::new(69, false)),
                                );
                                values[2331] = Some(
                                    TermAction::Shift(ShiftTarget::new(72, false)),
                                );
                                values[2333] = Some(TermAction::Reduce(97));
                                values[2340] = Some(TermAction::Reduce(97));
                                values[2344] = Some(TermAction::Reduce(97));
                                values[2356] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[2357] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[2360] = Some(TermAction::Reduce(97));
                                values[2361] = Some(TermAction::Reduce(97));
                                values[2394] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2395] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2414] = Some(TermAction::Reduce(39));
                                values[2415] = Some(TermAction::Reduce(39));
                                values[2426] = Some(TermAction::Reduce(39));
                                values[2428] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2429] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2435] = Some(TermAction::Reduce(39));
                                values[2442] = Some(TermAction::Reduce(39));
                                values[2446] = Some(TermAction::Reduce(39));
                                values[2458] = Some(
                                    TermAction::Shift(ShiftTarget::new(73, false)),
                                );
                                values[2459] = Some(
                                    TermAction::Shift(ShiftTarget::new(73, false)),
                                );
                                values[2462] = Some(TermAction::Reduce(97));
                                values[2463] = Some(TermAction::Reduce(97));
                                values[2496] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2497] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2516] = Some(TermAction::Reduce(40));
                                values[2517] = Some(TermAction::Reduce(40));
                                values[2528] = Some(TermAction::Reduce(40));
                                values[2530] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2531] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2537] = Some(TermAction::Reduce(40));
                                values[2544] = Some(TermAction::Reduce(40));
                                values[2548] = Some(TermAction::Reduce(40));
                                values[2550] = Some(TermAction::Reduce(32));
                                values[2551] = Some(TermAction::Reduce(32));
                                values[2562] = Some(TermAction::Reduce(32));
                                values[2571] = Some(TermAction::Reduce(32));
                                values[2578] = Some(TermAction::Reduce(32));
                                values[2582] = Some(TermAction::Reduce(32));
                                values[2598] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2599] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[2618] = Some(TermAction::Reduce(34));
                                values[2619] = Some(TermAction::Reduce(34));
                                values[2630] = Some(TermAction::Reduce(34));
                                values[2631] = Some(TermAction::Reduce(34));
                                values[2632] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2633] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2636] = Some(TermAction::Reduce(34));
                                values[2637] = Some(TermAction::Reduce(34));
                                values[2639] = Some(TermAction::Reduce(34));
                                values[2646] = Some(TermAction::Reduce(34));
                                values[2650] = Some(TermAction::Reduce(34));
                                values[2664] = Some(
                                    TermAction::Shift(ShiftTarget::new(79, false)),
                                );
                                values[2673] = Some(
                                    TermAction::Shift(ShiftTarget::new(82, false)),
                                );
                                values[2686] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[2687] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[2692] = Some(TermAction::Reduce(97));
                                values[2693] = Some(TermAction::Reduce(97));
                                values[2695] = Some(TermAction::Reduce(97));
                                values[2697] = Some(TermAction::Reduce(97));
                                values[2700] = Some(TermAction::Reduce(97));
                                values[2701] = Some(TermAction::Reduce(97));
                                values[2706] = Some(TermAction::Reduce(97));
                                values[2713] = Some(TermAction::Reduce(97));
                                values[2715] = Some(TermAction::Reduce(97));
                                values[2732] = Some(TermAction::Reduce(51));
                                values[2741] = Some(TermAction::Reduce(51));
                                values[2760] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2761] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[2763] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[2765] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[2768] = Some(
                                    TermAction::Shift(ShiftTarget::new(65, false)),
                                );
                                values[2769] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[2774] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[2781] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, false)),
                                );
                                values[2783] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[2788] = Some(TermAction::Reduce(15));
                                values[2789] = Some(TermAction::Reduce(15));
                                values[2800] = Some(TermAction::Reduce(15));
                                values[2809] = Some(TermAction::Reduce(15));
                                values[2816] = Some(TermAction::Reduce(15));
                                values[2820] = Some(TermAction::Reduce(15));
                                values[2850] = Some(
                                    TermAction::Shift(ShiftTarget::new(84, false)),
                                );
                                values[2851] = Some(
                                    TermAction::Shift(ShiftTarget::new(41, false)),
                                );
                                values[2856] = Some(TermAction::Reduce(8));
                                values[2857] = Some(TermAction::Reduce(8));
                                values[2868] = Some(TermAction::Reduce(8));
                                values[2877] = Some(TermAction::Reduce(8));
                                values[2884] = Some(TermAction::Reduce(8));
                                values[2888] = Some(TermAction::Reduce(8));
                                values[2890] = Some(
                                    TermAction::Shift(ShiftTarget::new(86, false)),
                                );
                                values[2891] = Some(
                                    TermAction::Shift(ShiftTarget::new(87, false)),
                                );
                                values[2902] = Some(TermAction::Reduce(97));
                                values[2918] = Some(TermAction::Reduce(97));
                                values[2924] = Some(
                                    TermAction::Shift(ShiftTarget::new(86, false)),
                                );
                                values[2925] = Some(
                                    TermAction::Shift(ShiftTarget::new(87, false)),
                                );
                                values[2936] = Some(TermAction::Reduce(97));
                                values[2952] = Some(TermAction::Reduce(97));
                                values[2958] = Some(
                                    TermAction::Shift(ShiftTarget::new(86, false)),
                                );
                                values[2959] = Some(
                                    TermAction::Shift(ShiftTarget::new(87, false)),
                                );
                                values[2970] = Some(TermAction::Reduce(97));
                                values[2986] = Some(TermAction::Reduce(97));
                                values[2992] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, false)),
                                );
                                values[2993] = Some(
                                    TermAction::Shift(ShiftTarget::new(90, false)),
                                );
                                values[3024] = Some(TermAction::Reduce(97));
                                values[3026] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, false)),
                                );
                                values[3027] = Some(
                                    TermAction::Shift(ShiftTarget::new(90, false)),
                                );
                                values[3058] = Some(TermAction::Reduce(97));
                                values[3060] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, false)),
                                );
                                values[3061] = Some(
                                    TermAction::Shift(ShiftTarget::new(90, false)),
                                );
                                values[3092] = Some(TermAction::Reduce(97));
                                values
                            },
                            spans: &[],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 2912usize];
                                values[32] = Some(ShiftTarget::new(6, true));
                                values[38] = Some(ShiftTarget::new(6, false));
                                values[48] = Some(ShiftTarget::new(8, true));
                                values[62] = Some(ShiftTarget::new(8, false));
                                values[80] = Some(ShiftTarget::new(5, true));
                                values[94] = Some(ShiftTarget::new(5, false));
                                values[112] = Some(ShiftTarget::new(4, true));
                                values[126] = Some(ShiftTarget::new(4, false));
                                values[257] = Some(ShiftTarget::new(88, true));
                                values[258] = Some(ShiftTarget::new(88, false));
                                values[261] = Some(ShiftTarget::new(88, false));
                                values[263] = Some(ShiftTarget::new(88, false));
                                values[267] = Some(ShiftTarget::new(88, false));
                                values[268] = Some(ShiftTarget::new(65, true));
                                values[269] = Some(ShiftTarget::new(76, true));
                                values[273] = Some(ShiftTarget::new(88, false));
                                values[274] = Some(ShiftTarget::new(88, false));
                                values[275] = Some(ShiftTarget::new(88, false));
                                values[283] = Some(ShiftTarget::new(65, false));
                                values[493] = Some(ShiftTarget::new(17, true));
                                values[507] = Some(ShiftTarget::new(21, true));
                                values[570] = Some(ShiftTarget::new(18, true));
                                values[571] = Some(ShiftTarget::new(20, true));
                                values[603] = Some(ShiftTarget::new(19, true));
                                values[710] = Some(ShiftTarget::new(25, true));
                                values[720] = Some(ShiftTarget::new(26, true));
                                values[724] = Some(ShiftTarget::new(78, true));
                                values[734] = Some(ShiftTarget::new(26, false));
                                values[752] = Some(ShiftTarget::new(5, true));
                                values[766] = Some(ShiftTarget::new(5, false));
                                values[784] = Some(ShiftTarget::new(4, true));
                                values[798] = Some(ShiftTarget::new(4, false));
                                values[833] = Some(ShiftTarget::new(61, true));
                                values[834] = Some(ShiftTarget::new(61, false));
                                values[837] = Some(ShiftTarget::new(61, false));
                                values[839] = Some(ShiftTarget::new(61, false));
                                values[843] = Some(ShiftTarget::new(61, false));
                                values[844] = Some(ShiftTarget::new(65, true));
                                values[845] = Some(ShiftTarget::new(76, true));
                                values[849] = Some(ShiftTarget::new(61, false));
                                values[850] = Some(ShiftTarget::new(61, false));
                                values[851] = Some(ShiftTarget::new(61, false));
                                values[859] = Some(ShiftTarget::new(65, false));
                                values[899] = Some(ShiftTarget::new(33, true));
                                values[900] = Some(ShiftTarget::new(35, true));
                                values[912] = Some(ShiftTarget::new(83, true));
                                values[926] = Some(ShiftTarget::new(83, false));
                                values[944] = Some(ShiftTarget::new(5, true));
                                values[958] = Some(ShiftTarget::new(5, false));
                                values[976] = Some(ShiftTarget::new(4, true));
                                values[990] = Some(ShiftTarget::new(4, false));
                                values[1155] = Some(ShiftTarget::new(39, true));
                                values[1156] = Some(ShiftTarget::new(35, true));
                                values[1168] = Some(ShiftTarget::new(40, true));
                                values[1182] = Some(ShiftTarget::new(40, false));
                                values[1200] = Some(ShiftTarget::new(5, true));
                                values[1214] = Some(ShiftTarget::new(5, false));
                                values[1232] = Some(ShiftTarget::new(4, true));
                                values[1246] = Some(ShiftTarget::new(4, false));
                                values[1287] = Some(ShiftTarget::new(54, true));
                                values[1320] = Some(ShiftTarget::new(49, true));
                                values[1333] = Some(ShiftTarget::new(50, true));
                                values[1334] = Some(ShiftTarget::new(52, true));
                                values[1335] = Some(ShiftTarget::new(49, false));
                                values[1353] = Some(ShiftTarget::new(48, true));
                                values[1386] = Some(ShiftTarget::new(44, true));
                                values[1400] = Some(ShiftTarget::new(44, false));
                                values[1401] = Some(ShiftTarget::new(44, false));
                                values[1403] = Some(ShiftTarget::new(44, false));
                                values[1418] = Some(ShiftTarget::new(45, true));
                                values[1432] = Some(ShiftTarget::new(45, false));
                                values[1433] = Some(ShiftTarget::new(45, false));
                                values[1435] = Some(ShiftTarget::new(45, false));
                                values[1450] = Some(ShiftTarget::new(46, true));
                                values[1464] = Some(ShiftTarget::new(46, false));
                                values[1465] = Some(ShiftTarget::new(46, false));
                                values[1467] = Some(ShiftTarget::new(46, false));
                                values[1482] = Some(ShiftTarget::new(47, true));
                                values[1496] = Some(ShiftTarget::new(47, false));
                                values[1497] = Some(ShiftTarget::new(47, false));
                                values[1499] = Some(ShiftTarget::new(47, false));
                                values[1608] = Some(ShiftTarget::new(51, true));
                                values[1623] = Some(ShiftTarget::new(51, false));
                                values[1744] = Some(ShiftTarget::new(57, true));
                                values[1758] = Some(ShiftTarget::new(57, false));
                                values[1776] = Some(ShiftTarget::new(5, true));
                                values[1790] = Some(ShiftTarget::new(5, false));
                                values[1808] = Some(ShiftTarget::new(4, true));
                                values[1822] = Some(ShiftTarget::new(4, false));
                                values[1862] = Some(ShiftTarget::new(59, true));
                                values[1872] = Some(ShiftTarget::new(60, true));
                                values[1886] = Some(ShiftTarget::new(60, false));
                                values[1921] = Some(ShiftTarget::new(85, true));
                                values[1922] = Some(ShiftTarget::new(85, false));
                                values[1925] = Some(ShiftTarget::new(85, false));
                                values[1927] = Some(ShiftTarget::new(85, false));
                                values[1931] = Some(ShiftTarget::new(85, false));
                                values[1932] = Some(ShiftTarget::new(65, true));
                                values[1933] = Some(ShiftTarget::new(76, true));
                                values[1937] = Some(ShiftTarget::new(85, false));
                                values[1938] = Some(ShiftTarget::new(85, false));
                                values[1939] = Some(ShiftTarget::new(85, false));
                                values[1947] = Some(ShiftTarget::new(65, false));
                                values[1968] = Some(ShiftTarget::new(64, true));
                                values[1982] = Some(ShiftTarget::new(64, false));
                                values[2000] = Some(ShiftTarget::new(5, true));
                                values[2014] = Some(ShiftTarget::new(5, false));
                                values[2032] = Some(ShiftTarget::new(4, true));
                                values[2046] = Some(ShiftTarget::new(4, false));
                                values[2108] = Some(ShiftTarget::new(68, false));
                                values[2109] = Some(ShiftTarget::new(68, true));
                                values[2138] = Some(ShiftTarget::new(67, true));
                                values[2139] = Some(ShiftTarget::new(20, true));
                                values[2171] = Some(ShiftTarget::new(19, true));
                                values[2190] = Some(ShiftTarget::new(75, true));
                                values[2206] = Some(ShiftTarget::new(75, false));
                                values[2223] = Some(ShiftTarget::new(70, true));
                                values[2238] = Some(ShiftTarget::new(70, false));
                                values[2266] = Some(ShiftTarget::new(71, true));
                                values[2267] = Some(ShiftTarget::new(20, true));
                                values[2299] = Some(ShiftTarget::new(19, true));
                                values[2319] = Some(ShiftTarget::new(73, true));
                                values[2334] = Some(ShiftTarget::new(73, false));
                                values[2362] = Some(ShiftTarget::new(74, true));
                                values[2363] = Some(ShiftTarget::new(20, true));
                                values[2395] = Some(ShiftTarget::new(19, true));
                                values[2458] = Some(ShiftTarget::new(77, true));
                                values[2459] = Some(ShiftTarget::new(20, true));
                                values[2491] = Some(ShiftTarget::new(19, true));
                                values[2534] = Some(ShiftTarget::new(80, true));
                                values[2544] = Some(ShiftTarget::new(81, true));
                                values[2558] = Some(ShiftTarget::new(81, false));
                                values[2593] = Some(ShiftTarget::new(61, true));
                                values[2594] = Some(ShiftTarget::new(61, false));
                                values[2597] = Some(ShiftTarget::new(61, false));
                                values[2599] = Some(ShiftTarget::new(61, false));
                                values[2603] = Some(ShiftTarget::new(61, false));
                                values[2604] = Some(ShiftTarget::new(65, true));
                                values[2605] = Some(ShiftTarget::new(76, true));
                                values[2609] = Some(ShiftTarget::new(61, false));
                                values[2610] = Some(ShiftTarget::new(61, false));
                                values[2611] = Some(ShiftTarget::new(61, false));
                                values[2619] = Some(ShiftTarget::new(65, false));
                                values[2663] = Some(ShiftTarget::new(54, true));
                                values[2736] = Some(ShiftTarget::new(64, true));
                                values[2750] = Some(ShiftTarget::new(64, false));
                                values[2768] = Some(ShiftTarget::new(5, true));
                                values[2782] = Some(ShiftTarget::new(5, false));
                                values[2800] = Some(ShiftTarget::new(4, true));
                                values[2814] = Some(ShiftTarget::new(4, false));
                                values[2832] = Some(ShiftTarget::new(64, true));
                                values[2846] = Some(ShiftTarget::new(64, false));
                                values[2864] = Some(ShiftTarget::new(5, true));
                                values[2878] = Some(ShiftTarget::new(5, false));
                                values[2896] = Some(ShiftTarget::new(4, true));
                                values[2910] = Some(ShiftTarget::new(4, false));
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
        