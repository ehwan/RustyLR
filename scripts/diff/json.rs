
// ================================User Codes Begin================================

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 31
# of states: 90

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
34: Integer -> ['1'-'9'] Digit+
35: Integer -> '-' ['0'-'9']
36: Integer -> '-' ['1'-'9'] Digit+
37: Exponent -> ""
38: Exponent -> 'E' Sign Digit+
39: Exponent -> 'e' Sign Digit+
40: Sign -> ""
41: Sign -> '+'
42: Sign -> '-'
43: WS -> ""
44: WS -> ' ' WS
45: WS -> ['\t', '\n', '\r'] WS
46: "true" -> 't' 'r' 'u' 'e'
47: "false" -> 'f' 'a' 'l' 's' 'e'
48: "null" -> 'n' 'u' 'l' 'l'
49: $sep(Element, ',', +) -> Element
50: $sep(Element, ',', +) -> $sep(Element, ',', +) ',' Element
51: Character+ -> Character
52: Character+ -> Character+ Character
53: Character* -> Character+
54: Character* ->
55: [' '-'\u{10ffff}']-'"'-'\\' -> ' '
56: [' '-'\u{10ffff}']-'"'-'\\' -> ['!', '#'-'*', ..., '~'-'\u{10ffff}']
57: [' '-'\u{10ffff}']-'"'-'\\' -> '+'
58: [' '-'\u{10ffff}']-'"'-'\\' -> ','
59: [' '-'\u{10ffff}']-'"'-'\\' -> '-'
60: [' '-'\u{10ffff}']-'"'-'\\' -> '.'
61: [' '-'\u{10ffff}']-'"'-'\\' -> '/'
62: [' '-'\u{10ffff}']-'"'-'\\' -> '0'
63: [' '-'\u{10ffff}']-'"'-'\\' -> ['1'-'9']
64: [' '-'\u{10ffff}']-'"'-'\\' -> ':'
65: [' '-'\u{10ffff}']-'"'-'\\' -> ['A'-'D', 'F']
66: [' '-'\u{10ffff}']-'"'-'\\' -> 'E'
67: [' '-'\u{10ffff}']-'"'-'\\' -> '['
68: [' '-'\u{10ffff}']-'"'-'\\' -> ']'
69: [' '-'\u{10ffff}']-'"'-'\\' -> 'a'
70: [' '-'\u{10ffff}']-'"'-'\\' -> 'b'
71: [' '-'\u{10ffff}']-'"'-'\\' -> ['c'-'d']
72: [' '-'\u{10ffff}']-'"'-'\\' -> 'e'
73: [' '-'\u{10ffff}']-'"'-'\\' -> 'f'
74: [' '-'\u{10ffff}']-'"'-'\\' -> 'l'
75: [' '-'\u{10ffff}']-'"'-'\\' -> 'n'
76: [' '-'\u{10ffff}']-'"'-'\\' -> 'r'
77: [' '-'\u{10ffff}']-'"'-'\\' -> 's'
78: [' '-'\u{10ffff}']-'"'-'\\' -> 't'
79: [' '-'\u{10ffff}']-'"'-'\\' -> 'u'
80: [' '-'\u{10ffff}']-'"'-'\\' -> '{'
81: [' '-'\u{10ffff}']-'"'-'\\' -> '}'
82: ['A'-'F'] -> ['A'-'D', 'F']
83: ['A'-'F'] -> 'E'
84: ['a'-'f'] -> 'a'
85: ['a'-'f'] -> 'b'
86: ['a'-'f'] -> ['c'-'d']
87: ['a'-'f'] -> 'e'
88: ['a'-'f'] -> 'f'
89: Digit+ -> ['0'-'9']
90: Digit+ -> Digit+ ['0'-'9']
91: ['0'-'9'] -> '0'
92: ['0'-'9'] -> ['1'-'9']
93: ('.', Digits) -> '.' Digit+
94: ('.', Digits)? -> ('.', Digits)
95: ('.', Digits)? ->
96: "" ->
97: Augmented -> VirtualStart(0) Json eof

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
        assert!(value < 31usize, "Non-terminal index out of bounds");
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
            54usize | 95usize | 96usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            11usize | 49usize | 51usize | 53usize | 89usize | 92usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            18usize | 34usize | 35usize | 44usize | 45usize | 52usize | 90usize
            | 93usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                let new_len = data_stack.len() - 2usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            8usize | 9usize | 12usize | 14usize | 15usize | 16usize | 17usize | 32usize
            | 36usize | 38usize | 39usize | 50usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 3usize);
                }
                let new_len = data_stack.len() - 3usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            46usize | 48usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 4usize);
                }
                let new_len = data_stack.len() - 4usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            13usize | 28usize | 47usize => {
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
            49usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108913u32),
            50usize => ::rusty_lr::parser::table::FoldAction::from_packed(50397234u32),
            51usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108915u32),
            52usize => ::rusty_lr::parser::table::FoldAction::from_packed(50331700u32),
            89usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108953u32),
            90usize => ::rusty_lr::parser::table::FoldAction::from_packed(50331738u32),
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
    ::rusty_lr::parser::table::FlatActions<u8, u8, 34usize, 31usize, false>,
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
            9, 9, 9, 10, 10, 10, 11, 12, 12, 12, 12, 13, 13, 13, 14, 14, 14, 15, 15, 15,
            16, 17, 18, 19, 19, 20, 20, 21, 21, 22, 22, 22, 22, 22, 22, 22, 22, 22, 22,
            22, 22, 22, 22, 22, 22, 22, 22, 22, 22, 22, 22, 22, 22, 22, 22, 22, 23, 23,
            24, 24, 24, 24, 24, 25, 25, 26, 26, 27, 28, 28, 29, 30,
        ],
        rule_lengths: &[
            1, 1, 1, 1, 1, 1, 1, 1, 3, 3, 3, 1, 3, 5, 3, 3, 3, 3, 2, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 5, 1, 1, 1, 3, 1, 2, 2, 3, 1, 3, 3, 1, 1, 1, 1, 2, 2, 4, 5, 4, 1, 3, 1,
            2, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 2, 1, 0, 0, 3,
        ],
        shift_term_data: &[
            2147516449, 65536, 98305, 65536, 98305, 65536, 98305, 2147713056, 294918,
            360455, 425993, 491531, 2162702, 688143, 753684, 950299, 1376285, 655374,
            524303, 622606, 622607, 589838, 589839, 622606, 622607, 589838, 589839,
            786432, 819201, 786432, 819201, 786432, 819201, 294918, 360455, 425993,
            491531, 2162702, 688143, 753684, 917525, 950299, 1376285, 983040, 1015809,
            2148532255, 983040, 1015809, 983040, 1015809, 1081372, 1146908, 1212428,
            1245184, 1277953, 1245184, 1277953, 1245184, 1277953, 1376285, 1638401,
            1638403, 1638404, 1638405, 1638406, 1638407, 1638408, 1638409, 1638410,
            1638411, 1638412, 1638413, 1638414, 1638415, 1638416, 1638417, 1638418,
            1638419, 1638420, 1638421, 1638422, 1638423, 1638424, 1638425, 1638426,
            1638427, 1638428, 1409054, 1605636, 1605637, 1605638, 1605639, 1605640,
            1605641, 1441818, 1605661, 1605662, 1474565, 1474566, 1474574, 1474575,
            1474577, 1474578, 1474579, 1474582, 1474583, 1507333, 1507334, 1507342,
            1507343, 1507345, 1507346, 1507347, 1507350, 1507351, 1540101, 1540102,
            1540110, 1540111, 1540113, 1540114, 1540115, 1540118, 1540119, 1572869,
            1572870, 1572878, 1572879, 1572881, 1572882, 1572883, 1572886, 1572887,
            1703937, 1703939, 1703940, 1703941, 1703942, 1703943, 1703944, 1703945,
            1703946, 1703947, 1703948, 1703949, 1703950, 1703951, 1703952, 1703953,
            1703954, 1703955, 1703956, 1703957, 1703958, 1703959, 1703960, 1703961,
            1703962, 1703963, 1703964, 1409054, 1769501, 1835008, 1867777, 1835008,
            1867777, 1835008, 1867777, 1933328, 65536, 98305, 294918, 360455, 425993,
            491531, 2162702, 688143, 753684, 950299, 1376285, 2064384, 2097153, 2064384,
            2097153, 2064384, 2097153, 2195469, 622606, 622607, 589838, 589839, 2293778,
            2392083, 2326538, 2326539, 622606, 622607, 589838, 589839, 2424842, 2424843,
            622606, 622607, 589838, 589839, 2555916, 2654229, 65536, 98305, 294918,
            360455, 425993, 491531, 2162702, 688143, 753684, 950299, 1376285, 2719772,
            1376285, 2785280, 2818049, 2785280, 2818049, 2785280, 2818049, 2883584,
            2916353, 2883584, 2916353, 2883584, 2916353,
        ],
        shift_term_offsets: &[
            0, 1, 3, 5, 7, 7, 7, 8, 8, 17, 17, 17, 17, 17, 17, 17, 19, 21, 23, 23, 23,
            23, 25, 27, 29, 31, 33, 33, 43, 43, 46, 48, 50, 51, 51, 52, 52, 53, 55, 57,
            59, 59, 60, 88, 97, 106, 115, 124, 133, 133, 133, 133, 161, 161, 162, 162,
            164, 166, 168, 169, 171, 171, 180, 182, 184, 186, 186, 187, 189, 191, 193,
            195, 197, 199, 201, 203, 205, 205, 207, 209, 209, 218, 218, 220, 220, 222,
            224, 226, 228, 230, 232,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2147680256, 196614, 2147745807, 262173, 2147647503, 163869, 2147614735,
            131101, 2150334465, 2850818, 2850821, 2850823, 2850827, 2149646348, 2850832,
            2850833, 2850834, 2162714, 2148139034, 2148040729, 2148106266, 2148073498,
            2148204569, 2148106266, 2148073498, 2148335622, 2148368399, 2150006803,
            884765, 2147647503, 163869, 2147614735, 131101, 2149515265, 2031618, 2031621,
            2031623, 2031627, 2149646348, 2031632, 2031633, 2031634, 2162714, 2148597763,
            2148663300, 2150170639, 2687005, 2147647503, 163869, 2147614735, 131101,
            2148794371, 2148663300, 2148827151, 1343517, 2147647503, 163869, 2147614735,
            131101, 2149285895, 2149122056, 2149154836, 2149220373, 1638422, 2149089289,
            2148958218, 1474583, 1474584, 1474586, 2148990986, 1507351, 1507352, 1507354,
            2149023754, 1540119, 1540120, 1540122, 2149056522, 1572887, 1572888, 1572890,
            2149187592, 1703958, 2149384207, 1900573, 2147647503, 163869, 2147614735,
            131101, 2149449734, 2149482511, 1998877, 2150236161, 2752514, 2752517,
            2752519, 2752523, 2149646348, 2752528, 2752529, 2752530, 2162714, 2149613583,
            2129949, 2147647503, 163869, 2147614735, 131101, 2261019, 2149744668,
            2149711897, 2148106266, 2148073498, 2149974029, 2490397, 2149810190, 2326557,
            2149842969, 2148106266, 2148073498, 2149908494, 2424861, 2149941273,
            2148106266, 2148073498, 2150072326, 2150105103, 2621469, 2149515265, 2031618,
            2031621, 2031623, 2031627, 2149646348, 2031632, 2031633, 2031634, 2162714,
            2149285895, 2149613583, 2129949, 2147647503, 163869, 2147614735, 131101,
            2149613583, 2129949, 2147647503, 163869, 2147614735, 131101,
        ],
        shift_nonterm_offsets: &[
            0, 0, 4, 6, 8, 8, 8, 8, 8, 18, 18, 18, 18, 18, 18, 18, 19, 21, 22, 22, 22,
            22, 24, 25, 29, 31, 33, 33, 43, 43, 47, 49, 51, 51, 51, 51, 51, 51, 55, 57,
            59, 59, 60, 64, 65, 69, 73, 77, 81, 81, 81, 81, 83, 83, 83, 83, 85, 87, 89,
            89, 92, 92, 102, 104, 106, 108, 108, 110, 112, 113, 115, 117, 119, 120, 122,
            124, 125, 125, 125, 128, 128, 138, 138, 139, 139, 141, 143, 145, 147, 149,
            151,
        ],
        reduce_data: &[
            6, 1, 96, 7, 1, 96, 9, 1, 96, 11, 1, 96, 14, 1, 96, 15, 1, 96, 20, 1, 96, 27,
            1, 96, 29, 1, 96, 6, 1, 96, 7, 1, 96, 9, 1, 96, 11, 1, 96, 14, 1, 96, 15, 1,
            96, 20, 1, 96, 27, 1, 96, 29, 1, 96, 6, 1, 96, 7, 1, 96, 9, 1, 96, 11, 1, 96,
            14, 1, 96, 15, 1, 96, 20, 1, 96, 27, 1, 96, 29, 1, 96, 6, 1, 44, 7, 1, 44, 9,
            1, 44, 11, 1, 44, 12, 1, 44, 14, 1, 44, 15, 1, 44, 16, 1, 44, 20, 1, 44, 21,
            1, 44, 27, 1, 44, 28, 1, 44, 29, 1, 44, 32, 1, 44, 6, 1, 45, 7, 1, 45, 9, 1,
            45, 11, 1, 45, 12, 1, 45, 14, 1, 45, 15, 1, 45, 16, 1, 45, 20, 1, 45, 21, 1,
            45, 27, 1, 45, 28, 1, 45, 29, 1, 45, 32, 1, 45, 0, 1, 47, 1, 1, 47, 12, 1,
            47, 21, 1, 47, 28, 1, 47, 32, 1, 47, 0, 1, 48, 1, 1, 48, 12, 1, 48, 21, 1,
            48, 28, 1, 48, 32, 1, 48, 0, 1, 46, 1, 1, 46, 12, 1, 46, 21, 1, 46, 28, 1,
            46, 32, 1, 46, 0, 1, 92, 1, 1, 92, 12, 1, 92, 13, 1, 92, 18, 1, 92, 19, 1,
            92, 21, 1, 92, 28, 1, 92, 32, 1, 92, 0, 1, 36, 1, 1, 36, 12, 1, 36, 13, 1,
            36, 18, 1, 36, 19, 1, 36, 21, 1, 36, 28, 1, 36, 32, 1, 36, 0, 1, 90, 1, 1,
            90, 12, 1, 90, 13, 1, 90, 14, 1, 90, 15, 1, 90, 18, 1, 90, 19, 1, 90, 21, 1,
            90, 28, 1, 90, 32, 1, 90, 0, 1, 89, 1, 1, 89, 12, 1, 89, 13, 1, 89, 14, 1,
            89, 15, 1, 89, 18, 1, 89, 19, 1, 89, 21, 1, 89, 28, 1, 89, 32, 1, 89, 0, 1,
            35, 1, 1, 35, 12, 1, 35, 13, 1, 35, 18, 1, 35, 19, 1, 35, 21, 1, 35, 28, 1,
            35, 32, 1, 35, 0, 1, 92, 1, 1, 92, 12, 1, 92, 13, 1, 92, 18, 1, 92, 19, 1,
            92, 21, 1, 92, 28, 1, 92, 32, 1, 92, 0, 1, 34, 1, 1, 34, 12, 1, 34, 13, 1,
            34, 18, 1, 34, 19, 1, 34, 21, 1, 34, 28, 1, 34, 32, 1, 34, 6, 1, 96, 7, 1,
            96, 9, 1, 96, 11, 1, 96, 14, 1, 96, 15, 1, 96, 20, 1, 96, 21, 1, 96, 27, 1,
            96, 29, 1, 96, 6, 1, 96, 7, 1, 96, 9, 1, 96, 11, 1, 96, 14, 1, 96, 15, 1, 96,
            20, 1, 96, 21, 1, 96, 27, 1, 96, 29, 1, 96, 6, 1, 96, 7, 1, 96, 9, 1, 96, 11,
            1, 96, 14, 1, 96, 15, 1, 96, 20, 1, 96, 21, 1, 96, 27, 1, 96, 29, 1, 96, 12,
            1, 49, 21, 1, 49, 0, 1, 14, 1, 1, 14, 12, 1, 14, 21, 1, 14, 28, 1, 14, 32, 1,
            14, 28, 1, 96, 29, 1, 96, 28, 1, 96, 29, 1, 96, 28, 1, 96, 29, 1, 96, 0, 1,
            10, 1, 1, 10, 12, 1, 10, 21, 1, 10, 28, 1, 10, 32, 1, 10, 0, 1, 9, 1, 1, 9,
            12, 1, 9, 21, 1, 9, 28, 1, 9, 32, 1, 9, 28, 1, 11, 29, 1, 96, 29, 1, 96, 29,
            1, 96, 28, 1, 12, 29, 1, 54, 1, 1, 28, 3, 1, 28, 4, 1, 28, 5, 1, 28, 6, 1,
            28, 7, 1, 28, 8, 1, 28, 9, 1, 28, 10, 1, 28, 11, 1, 28, 12, 1, 28, 13, 1, 28,
            14, 1, 28, 15, 1, 28, 16, 1, 28, 17, 1, 28, 18, 1, 28, 19, 1, 28, 20, 1, 28,
            21, 1, 28, 22, 1, 28, 23, 1, 28, 24, 1, 28, 25, 1, 28, 26, 1, 28, 27, 1, 28,
            28, 1, 28, 29, 1, 28, 30, 1, 28, 1, 1, 18, 3, 1, 18, 4, 1, 18, 5, 1, 18, 6,
            1, 18, 7, 1, 18, 8, 1, 18, 9, 1, 18, 10, 1, 18, 11, 1, 18, 12, 1, 18, 13, 1,
            18, 14, 1, 18, 15, 1, 18, 16, 1, 18, 17, 1, 18, 18, 1, 18, 19, 1, 18, 20, 1,
            18, 21, 1, 18, 22, 1, 18, 23, 1, 18, 24, 1, 18, 25, 1, 18, 26, 1, 18, 27, 1,
            18, 28, 1, 18, 29, 1, 18, 30, 1, 18, 1, 1, 51, 3, 1, 51, 4, 1, 51, 5, 1, 51,
            6, 1, 51, 7, 1, 51, 8, 1, 51, 9, 1, 51, 10, 1, 51, 11, 1, 51, 12, 1, 51, 13,
            1, 51, 14, 1, 51, 15, 1, 51, 16, 1, 51, 17, 1, 51, 18, 1, 51, 19, 1, 51, 20,
            1, 51, 21, 1, 51, 22, 1, 51, 23, 1, 51, 24, 1, 51, 25, 1, 51, 26, 1, 51, 27,
            1, 51, 28, 1, 51, 29, 1, 51, 30, 1, 51, 29, 1, 53, 1, 1, 52, 3, 1, 52, 4, 1,
            52, 5, 1, 52, 6, 1, 52, 7, 1, 52, 8, 1, 52, 9, 1, 52, 10, 1, 52, 11, 1, 52,
            12, 1, 52, 13, 1, 52, 14, 1, 52, 15, 1, 52, 16, 1, 52, 17, 1, 52, 18, 1, 52,
            19, 1, 52, 20, 1, 52, 21, 1, 52, 22, 1, 52, 23, 1, 52, 24, 1, 52, 25, 1, 52,
            26, 1, 52, 27, 1, 52, 28, 1, 52, 29, 1, 52, 30, 1, 52, 0, 1, 17, 1, 1, 17,
            12, 1, 17, 16, 1, 17, 21, 1, 17, 28, 1, 17, 32, 1, 17, 16, 1, 96, 16, 1, 96,
            16, 1, 96, 6, 1, 96, 7, 1, 96, 9, 1, 96, 11, 1, 96, 14, 1, 96, 15, 1, 96, 20,
            1, 96, 27, 1, 96, 29, 1, 96, 12, 1, 13, 28, 1, 13, 12, 1, 96, 21, 1, 96, 12,
            1, 96, 21, 1, 96, 12, 1, 96, 21, 1, 96, 12, 1, 16, 21, 1, 16, 28, 1, 16, 32,
            1, 16, 0, 1, 95, 1, 1, 95, 12, 1, 95, 18, 1, 95, 19, 1, 95, 21, 1, 95, 28, 1,
            95, 32, 1, 95, 0, 1, 93, 1, 1, 93, 12, 1, 93, 18, 1, 93, 19, 1, 93, 21, 1,
            93, 28, 1, 93, 32, 1, 93, 0, 1, 96, 1, 1, 96, 12, 1, 96, 21, 1, 96, 28, 1,
            96, 32, 1, 96, 14, 1, 96, 15, 1, 96, 0, 1, 38, 1, 1, 38, 12, 1, 38, 21, 1,
            38, 28, 1, 38, 32, 1, 38, 14, 1, 96, 15, 1, 96, 0, 1, 39, 1, 1, 39, 12, 1,
            39, 21, 1, 39, 28, 1, 39, 32, 1, 39, 0, 1, 32, 1, 1, 32, 12, 1, 32, 21, 1,
            32, 28, 1, 32, 32, 1, 32, 6, 1, 96, 7, 1, 96, 9, 1, 96, 11, 1, 96, 14, 1, 96,
            15, 1, 96, 20, 1, 96, 27, 1, 96, 29, 1, 96, 12, 1, 50, 21, 1, 50, 0, 1, 15,
            1, 1, 15, 12, 1, 15, 21, 1, 15, 28, 1, 15, 32, 1, 15, 0, 1, 8, 1, 1, 8, 12,
            1, 8, 21, 1, 8, 28, 1, 8, 32, 1, 8, 12, 1, 96, 28, 1, 96, 12, 1, 96, 28, 1,
            96, 12, 1, 96, 28, 1, 96, 32, 1, 96, 32, 1, 96, 32, 1, 96,
        ],
        reduce_offsets: &[
            0, 0, 27, 54, 81, 123, 165, 165, 165, 165, 165, 183, 183, 201, 201, 219, 219,
            246, 273, 306, 339, 366, 393, 420, 450, 480, 510, 516, 516, 534, 540, 546,
            552, 552, 570, 570, 588, 591, 594, 597, 600, 603, 603, 606, 606, 606, 606,
            606, 606, 693, 780, 867, 870, 957, 957, 978, 981, 984, 987, 987, 1014, 1020,
            1020, 1026, 1032, 1038, 1050, 1074, 1074, 1098, 1116, 1122, 1122, 1140, 1146,
            1146, 1164, 1182, 1182, 1209, 1215, 1215, 1233, 1233, 1251, 1257, 1263, 1269,
            1272, 1275, 1278,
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
        static ACTIONS: [u32; 3060usize] = Parser::__ROWS.actions::<3060usize>(34usize);
        static GOTOS: [u16; 2790usize] = Parser::__ROWS.gotos::<2790usize>(31usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 34usize,
            goto_width: 31usize,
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
            }; 98usize];
            let mut i = 0;
            while i < 98usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 90usize];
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
                                let mut values = [const { None }; 3060usize];
                                values[33] = Some(
                                    TermAction::Shift(ShiftTarget::new(1, true)),
                                );
                                values[34] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[35] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[40] = Some(TermAction::Reduce(96));
                                values[41] = Some(TermAction::Reduce(96));
                                values[43] = Some(TermAction::Reduce(96));
                                values[45] = Some(TermAction::Reduce(96));
                                values[48] = Some(TermAction::Reduce(96));
                                values[49] = Some(TermAction::Reduce(96));
                                values[54] = Some(TermAction::Reduce(96));
                                values[61] = Some(TermAction::Reduce(96));
                                values[63] = Some(TermAction::Reduce(96));
                                values[68] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[69] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[74] = Some(TermAction::Reduce(96));
                                values[75] = Some(TermAction::Reduce(96));
                                values[77] = Some(TermAction::Reduce(96));
                                values[79] = Some(TermAction::Reduce(96));
                                values[82] = Some(TermAction::Reduce(96));
                                values[83] = Some(TermAction::Reduce(96));
                                values[88] = Some(TermAction::Reduce(96));
                                values[95] = Some(TermAction::Reduce(96));
                                values[97] = Some(TermAction::Reduce(96));
                                values[102] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[103] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[108] = Some(TermAction::Reduce(96));
                                values[109] = Some(TermAction::Reduce(96));
                                values[111] = Some(TermAction::Reduce(96));
                                values[113] = Some(TermAction::Reduce(96));
                                values[116] = Some(TermAction::Reduce(96));
                                values[117] = Some(TermAction::Reduce(96));
                                values[122] = Some(TermAction::Reduce(96));
                                values[129] = Some(TermAction::Reduce(96));
                                values[131] = Some(TermAction::Reduce(96));
                                values[142] = Some(TermAction::Reduce(44));
                                values[143] = Some(TermAction::Reduce(44));
                                values[145] = Some(TermAction::Reduce(44));
                                values[147] = Some(TermAction::Reduce(44));
                                values[148] = Some(TermAction::Reduce(44));
                                values[150] = Some(TermAction::Reduce(44));
                                values[151] = Some(TermAction::Reduce(44));
                                values[152] = Some(TermAction::Reduce(44));
                                values[156] = Some(TermAction::Reduce(44));
                                values[157] = Some(TermAction::Reduce(44));
                                values[163] = Some(TermAction::Reduce(44));
                                values[164] = Some(TermAction::Reduce(44));
                                values[165] = Some(TermAction::Reduce(44));
                                values[168] = Some(TermAction::Reduce(44));
                                values[176] = Some(TermAction::Reduce(45));
                                values[177] = Some(TermAction::Reduce(45));
                                values[179] = Some(TermAction::Reduce(45));
                                values[181] = Some(TermAction::Reduce(45));
                                values[182] = Some(TermAction::Reduce(45));
                                values[184] = Some(TermAction::Reduce(45));
                                values[185] = Some(TermAction::Reduce(45));
                                values[186] = Some(TermAction::Reduce(45));
                                values[190] = Some(TermAction::Reduce(45));
                                values[191] = Some(TermAction::Reduce(45));
                                values[197] = Some(TermAction::Reduce(45));
                                values[198] = Some(TermAction::Reduce(45));
                                values[199] = Some(TermAction::Reduce(45));
                                values[202] = Some(TermAction::Reduce(45));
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
                                    TermAction::Shift(ShiftTarget::new(66, false)),
                                );
                                values[287] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[292] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[299] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, false)),
                                );
                                values[301] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, false)),
                                );
                                values[340] = Some(TermAction::Reduce(47));
                                values[341] = Some(TermAction::Reduce(47));
                                values[352] = Some(TermAction::Reduce(47));
                                values[361] = Some(TermAction::Reduce(47));
                                values[368] = Some(TermAction::Reduce(47));
                                values[372] = Some(TermAction::Reduce(47));
                                values[408] = Some(TermAction::Reduce(48));
                                values[409] = Some(TermAction::Reduce(48));
                                values[420] = Some(TermAction::Reduce(48));
                                values[429] = Some(TermAction::Reduce(48));
                                values[436] = Some(TermAction::Reduce(48));
                                values[440] = Some(TermAction::Reduce(48));
                                values[476] = Some(TermAction::Reduce(46));
                                values[477] = Some(TermAction::Reduce(46));
                                values[488] = Some(TermAction::Reduce(46));
                                values[497] = Some(TermAction::Reduce(46));
                                values[504] = Some(TermAction::Reduce(46));
                                values[508] = Some(TermAction::Reduce(46));
                                values[524] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[525] = Some(
                                    TermAction::Shift(ShiftTarget::new(16, false)),
                                );
                                values[544] = Some(TermAction::Reduce(92));
                                values[545] = Some(TermAction::Reduce(92));
                                values[556] = Some(TermAction::Reduce(92));
                                values[557] = Some(TermAction::Reduce(92));
                                values[558] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[559] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[562] = Some(TermAction::Reduce(92));
                                values[563] = Some(TermAction::Reduce(92));
                                values[565] = Some(TermAction::Reduce(92));
                                values[572] = Some(TermAction::Reduce(92));
                                values[576] = Some(TermAction::Reduce(92));
                                values[578] = Some(TermAction::Reduce(36));
                                values[579] = Some(TermAction::Reduce(36));
                                values[590] = Some(TermAction::Reduce(36));
                                values[591] = Some(TermAction::Reduce(36));
                                values[592] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[593] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[596] = Some(TermAction::Reduce(36));
                                values[597] = Some(TermAction::Reduce(36));
                                values[599] = Some(TermAction::Reduce(36));
                                values[606] = Some(TermAction::Reduce(36));
                                values[610] = Some(TermAction::Reduce(36));
                                values[612] = Some(TermAction::Reduce(90));
                                values[613] = Some(TermAction::Reduce(90));
                                values[624] = Some(TermAction::Reduce(90));
                                values[625] = Some(TermAction::Reduce(90));
                                values[626] = Some(TermAction::Reduce(90));
                                values[627] = Some(TermAction::Reduce(90));
                                values[630] = Some(TermAction::Reduce(90));
                                values[631] = Some(TermAction::Reduce(90));
                                values[633] = Some(TermAction::Reduce(90));
                                values[640] = Some(TermAction::Reduce(90));
                                values[644] = Some(TermAction::Reduce(90));
                                values[646] = Some(TermAction::Reduce(89));
                                values[647] = Some(TermAction::Reduce(89));
                                values[658] = Some(TermAction::Reduce(89));
                                values[659] = Some(TermAction::Reduce(89));
                                values[660] = Some(TermAction::Reduce(89));
                                values[661] = Some(TermAction::Reduce(89));
                                values[664] = Some(TermAction::Reduce(89));
                                values[665] = Some(TermAction::Reduce(89));
                                values[667] = Some(TermAction::Reduce(89));
                                values[674] = Some(TermAction::Reduce(89));
                                values[678] = Some(TermAction::Reduce(89));
                                values[680] = Some(TermAction::Reduce(35));
                                values[681] = Some(TermAction::Reduce(35));
                                values[692] = Some(TermAction::Reduce(35));
                                values[693] = Some(TermAction::Reduce(35));
                                values[698] = Some(TermAction::Reduce(35));
                                values[699] = Some(TermAction::Reduce(35));
                                values[701] = Some(TermAction::Reduce(35));
                                values[708] = Some(TermAction::Reduce(35));
                                values[712] = Some(TermAction::Reduce(35));
                                values[714] = Some(TermAction::Reduce(92));
                                values[715] = Some(TermAction::Reduce(92));
                                values[726] = Some(TermAction::Reduce(92));
                                values[727] = Some(TermAction::Reduce(92));
                                values[728] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[729] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[732] = Some(TermAction::Reduce(92));
                                values[733] = Some(TermAction::Reduce(92));
                                values[735] = Some(TermAction::Reduce(92));
                                values[742] = Some(TermAction::Reduce(92));
                                values[746] = Some(TermAction::Reduce(92));
                                values[748] = Some(TermAction::Reduce(34));
                                values[749] = Some(TermAction::Reduce(34));
                                values[760] = Some(TermAction::Reduce(34));
                                values[761] = Some(TermAction::Reduce(34));
                                values[762] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[763] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[766] = Some(TermAction::Reduce(34));
                                values[767] = Some(TermAction::Reduce(34));
                                values[769] = Some(TermAction::Reduce(34));
                                values[776] = Some(TermAction::Reduce(34));
                                values[780] = Some(TermAction::Reduce(34));
                                values[782] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, false)),
                                );
                                values[783] = Some(
                                    TermAction::Shift(ShiftTarget::new(25, false)),
                                );
                                values[788] = Some(TermAction::Reduce(96));
                                values[789] = Some(TermAction::Reduce(96));
                                values[791] = Some(TermAction::Reduce(96));
                                values[793] = Some(TermAction::Reduce(96));
                                values[796] = Some(TermAction::Reduce(96));
                                values[797] = Some(TermAction::Reduce(96));
                                values[802] = Some(TermAction::Reduce(96));
                                values[803] = Some(TermAction::Reduce(96));
                                values[809] = Some(TermAction::Reduce(96));
                                values[811] = Some(TermAction::Reduce(96));
                                values[816] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, false)),
                                );
                                values[817] = Some(
                                    TermAction::Shift(ShiftTarget::new(25, false)),
                                );
                                values[822] = Some(TermAction::Reduce(96));
                                values[823] = Some(TermAction::Reduce(96));
                                values[825] = Some(TermAction::Reduce(96));
                                values[827] = Some(TermAction::Reduce(96));
                                values[830] = Some(TermAction::Reduce(96));
                                values[831] = Some(TermAction::Reduce(96));
                                values[836] = Some(TermAction::Reduce(96));
                                values[837] = Some(TermAction::Reduce(96));
                                values[843] = Some(TermAction::Reduce(96));
                                values[845] = Some(TermAction::Reduce(96));
                                values[850] = Some(
                                    TermAction::Shift(ShiftTarget::new(24, false)),
                                );
                                values[851] = Some(
                                    TermAction::Shift(ShiftTarget::new(25, false)),
                                );
                                values[856] = Some(TermAction::Reduce(96));
                                values[857] = Some(TermAction::Reduce(96));
                                values[859] = Some(TermAction::Reduce(96));
                                values[861] = Some(TermAction::Reduce(96));
                                values[864] = Some(TermAction::Reduce(96));
                                values[865] = Some(TermAction::Reduce(96));
                                values[870] = Some(TermAction::Reduce(96));
                                values[871] = Some(TermAction::Reduce(96));
                                values[877] = Some(TermAction::Reduce(96));
                                values[879] = Some(TermAction::Reduce(96));
                                values[896] = Some(TermAction::Reduce(49));
                                values[905] = Some(TermAction::Reduce(49));
                                values[924] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[925] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[927] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[929] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[932] = Some(
                                    TermAction::Shift(ShiftTarget::new(66, false)),
                                );
                                values[933] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[938] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[939] = Some(
                                    TermAction::Shift(ShiftTarget::new(28, false)),
                                );
                                values[945] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, false)),
                                );
                                values[947] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, false)),
                                );
                                values[952] = Some(TermAction::Reduce(14));
                                values[953] = Some(TermAction::Reduce(14));
                                values[964] = Some(TermAction::Reduce(14));
                                values[973] = Some(TermAction::Reduce(14));
                                values[980] = Some(TermAction::Reduce(14));
                                values[984] = Some(TermAction::Reduce(14));
                                values[986] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[987] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, false)),
                                );
                                values[1014] = Some(TermAction::Reduce(96));
                                values[1015] = Some(TermAction::Reduce(96));
                                values[1017] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, true)),
                                );
                                values[1020] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[1021] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, false)),
                                );
                                values[1048] = Some(TermAction::Reduce(96));
                                values[1049] = Some(TermAction::Reduce(96));
                                values[1054] = Some(
                                    TermAction::Shift(ShiftTarget::new(30, false)),
                                );
                                values[1055] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, false)),
                                );
                                values[1082] = Some(TermAction::Reduce(96));
                                values[1083] = Some(TermAction::Reduce(96));
                                values[1116] = Some(
                                    TermAction::Shift(ShiftTarget::new(33, false)),
                                );
                                values[1122] = Some(TermAction::Reduce(10));
                                values[1123] = Some(TermAction::Reduce(10));
                                values[1134] = Some(TermAction::Reduce(10));
                                values[1143] = Some(TermAction::Reduce(10));
                                values[1150] = Some(TermAction::Reduce(10));
                                values[1154] = Some(TermAction::Reduce(10));
                                values[1184] = Some(
                                    TermAction::Shift(ShiftTarget::new(35, false)),
                                );
                                values[1190] = Some(TermAction::Reduce(9));
                                values[1191] = Some(TermAction::Reduce(9));
                                values[1202] = Some(TermAction::Reduce(9));
                                values[1211] = Some(TermAction::Reduce(9));
                                values[1218] = Some(TermAction::Reduce(9));
                                values[1222] = Some(TermAction::Reduce(9));
                                values[1236] = Some(
                                    TermAction::Shift(ShiftTarget::new(37, false)),
                                );
                                values[1252] = Some(TermAction::Reduce(11));
                                values[1258] = Some(
                                    TermAction::Shift(ShiftTarget::new(38, false)),
                                );
                                values[1259] = Some(
                                    TermAction::Shift(ShiftTarget::new(39, false)),
                                );
                                values[1287] = Some(TermAction::Reduce(96));
                                values[1292] = Some(
                                    TermAction::Shift(ShiftTarget::new(38, false)),
                                );
                                values[1293] = Some(
                                    TermAction::Shift(ShiftTarget::new(39, false)),
                                );
                                values[1321] = Some(TermAction::Reduce(96));
                                values[1326] = Some(
                                    TermAction::Shift(ShiftTarget::new(38, false)),
                                );
                                values[1327] = Some(
                                    TermAction::Shift(ShiftTarget::new(39, false)),
                                );
                                values[1355] = Some(TermAction::Reduce(96));
                                values[1388] = Some(TermAction::Reduce(12));
                                values[1423] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, false)),
                                );
                                values[1429] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1431] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1432] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1433] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1434] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1435] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1436] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1437] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1438] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1439] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1440] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1441] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1442] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1443] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1444] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1445] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1446] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1447] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1448] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1449] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1450] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1451] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1452] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1453] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1454] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1455] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1456] = Some(
                                    TermAction::Shift(ShiftTarget::new(50, false)),
                                );
                                values[1457] = Some(TermAction::Reduce(54));
                                values[1458] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
                                values[1466] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1467] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1468] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1469] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1470] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1471] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1488] = Some(
                                    TermAction::Shift(ShiftTarget::new(44, false)),
                                );
                                values[1491] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
                                );
                                values[1492] = Some(
                                    TermAction::Shift(ShiftTarget::new(49, false)),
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
                                values[1633] = Some(TermAction::Reduce(28));
                                values[1635] = Some(TermAction::Reduce(28));
                                values[1636] = Some(TermAction::Reduce(28));
                                values[1637] = Some(TermAction::Reduce(28));
                                values[1638] = Some(TermAction::Reduce(28));
                                values[1639] = Some(TermAction::Reduce(28));
                                values[1640] = Some(TermAction::Reduce(28));
                                values[1641] = Some(TermAction::Reduce(28));
                                values[1642] = Some(TermAction::Reduce(28));
                                values[1643] = Some(TermAction::Reduce(28));
                                values[1644] = Some(TermAction::Reduce(28));
                                values[1645] = Some(TermAction::Reduce(28));
                                values[1646] = Some(TermAction::Reduce(28));
                                values[1647] = Some(TermAction::Reduce(28));
                                values[1648] = Some(TermAction::Reduce(28));
                                values[1649] = Some(TermAction::Reduce(28));
                                values[1650] = Some(TermAction::Reduce(28));
                                values[1651] = Some(TermAction::Reduce(28));
                                values[1652] = Some(TermAction::Reduce(28));
                                values[1653] = Some(TermAction::Reduce(28));
                                values[1654] = Some(TermAction::Reduce(28));
                                values[1655] = Some(TermAction::Reduce(28));
                                values[1656] = Some(TermAction::Reduce(28));
                                values[1657] = Some(TermAction::Reduce(28));
                                values[1658] = Some(TermAction::Reduce(28));
                                values[1659] = Some(TermAction::Reduce(28));
                                values[1660] = Some(TermAction::Reduce(28));
                                values[1661] = Some(TermAction::Reduce(28));
                                values[1662] = Some(TermAction::Reduce(28));
                                values[1667] = Some(TermAction::Reduce(18));
                                values[1669] = Some(TermAction::Reduce(18));
                                values[1670] = Some(TermAction::Reduce(18));
                                values[1671] = Some(TermAction::Reduce(18));
                                values[1672] = Some(TermAction::Reduce(18));
                                values[1673] = Some(TermAction::Reduce(18));
                                values[1674] = Some(TermAction::Reduce(18));
                                values[1675] = Some(TermAction::Reduce(18));
                                values[1676] = Some(TermAction::Reduce(18));
                                values[1677] = Some(TermAction::Reduce(18));
                                values[1678] = Some(TermAction::Reduce(18));
                                values[1679] = Some(TermAction::Reduce(18));
                                values[1680] = Some(TermAction::Reduce(18));
                                values[1681] = Some(TermAction::Reduce(18));
                                values[1682] = Some(TermAction::Reduce(18));
                                values[1683] = Some(TermAction::Reduce(18));
                                values[1684] = Some(TermAction::Reduce(18));
                                values[1685] = Some(TermAction::Reduce(18));
                                values[1686] = Some(TermAction::Reduce(18));
                                values[1687] = Some(TermAction::Reduce(18));
                                values[1688] = Some(TermAction::Reduce(18));
                                values[1689] = Some(TermAction::Reduce(18));
                                values[1690] = Some(TermAction::Reduce(18));
                                values[1691] = Some(TermAction::Reduce(18));
                                values[1692] = Some(TermAction::Reduce(18));
                                values[1693] = Some(TermAction::Reduce(18));
                                values[1694] = Some(TermAction::Reduce(18));
                                values[1695] = Some(TermAction::Reduce(18));
                                values[1696] = Some(TermAction::Reduce(18));
                                values[1701] = Some(TermAction::Reduce(51));
                                values[1703] = Some(TermAction::Reduce(51));
                                values[1704] = Some(TermAction::Reduce(51));
                                values[1705] = Some(TermAction::Reduce(51));
                                values[1706] = Some(TermAction::Reduce(51));
                                values[1707] = Some(TermAction::Reduce(51));
                                values[1708] = Some(TermAction::Reduce(51));
                                values[1709] = Some(TermAction::Reduce(51));
                                values[1710] = Some(TermAction::Reduce(51));
                                values[1711] = Some(TermAction::Reduce(51));
                                values[1712] = Some(TermAction::Reduce(51));
                                values[1713] = Some(TermAction::Reduce(51));
                                values[1714] = Some(TermAction::Reduce(51));
                                values[1715] = Some(TermAction::Reduce(51));
                                values[1716] = Some(TermAction::Reduce(51));
                                values[1717] = Some(TermAction::Reduce(51));
                                values[1718] = Some(TermAction::Reduce(51));
                                values[1719] = Some(TermAction::Reduce(51));
                                values[1720] = Some(TermAction::Reduce(51));
                                values[1721] = Some(TermAction::Reduce(51));
                                values[1722] = Some(TermAction::Reduce(51));
                                values[1723] = Some(TermAction::Reduce(51));
                                values[1724] = Some(TermAction::Reduce(51));
                                values[1725] = Some(TermAction::Reduce(51));
                                values[1726] = Some(TermAction::Reduce(51));
                                values[1727] = Some(TermAction::Reduce(51));
                                values[1728] = Some(TermAction::Reduce(51));
                                values[1729] = Some(TermAction::Reduce(51));
                                values[1730] = Some(TermAction::Reduce(51));
                                values[1735] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1737] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1738] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1739] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1740] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1741] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1742] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1743] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1744] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1745] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1746] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1747] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1748] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1749] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1750] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1751] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1752] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1753] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1754] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1755] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1756] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1757] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1758] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1759] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1760] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1761] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1762] = Some(
                                    TermAction::Shift(ShiftTarget::new(52, false)),
                                );
                                values[1763] = Some(TermAction::Reduce(53));
                                values[1764] = Some(
                                    TermAction::Shift(ShiftTarget::new(43, false)),
                                );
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
                                values[1831] = Some(
                                    TermAction::Shift(ShiftTarget::new(54, false)),
                                );
                                values[1836] = Some(TermAction::Reduce(17));
                                values[1837] = Some(TermAction::Reduce(17));
                                values[1848] = Some(TermAction::Reduce(17));
                                values[1852] = Some(TermAction::Reduce(17));
                                values[1857] = Some(TermAction::Reduce(17));
                                values[1864] = Some(TermAction::Reduce(17));
                                values[1868] = Some(TermAction::Reduce(17));
                                values[1870] = Some(
                                    TermAction::Shift(ShiftTarget::new(56, false)),
                                );
                                values[1871] = Some(
                                    TermAction::Shift(ShiftTarget::new(57, false)),
                                );
                                values[1886] = Some(TermAction::Reduce(96));
                                values[1904] = Some(
                                    TermAction::Shift(ShiftTarget::new(56, false)),
                                );
                                values[1905] = Some(
                                    TermAction::Shift(ShiftTarget::new(57, false)),
                                );
                                values[1920] = Some(TermAction::Reduce(96));
                                values[1938] = Some(
                                    TermAction::Shift(ShiftTarget::new(56, false)),
                                );
                                values[1939] = Some(
                                    TermAction::Shift(ShiftTarget::new(57, false)),
                                );
                                values[1954] = Some(TermAction::Reduce(96));
                                values[1988] = Some(
                                    TermAction::Shift(ShiftTarget::new(59, false)),
                                );
                                values[2006] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[2007] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[2012] = Some(TermAction::Reduce(96));
                                values[2013] = Some(TermAction::Reduce(96));
                                values[2015] = Some(TermAction::Reduce(96));
                                values[2017] = Some(TermAction::Reduce(96));
                                values[2020] = Some(TermAction::Reduce(96));
                                values[2021] = Some(TermAction::Reduce(96));
                                values[2026] = Some(TermAction::Reduce(96));
                                values[2033] = Some(TermAction::Reduce(96));
                                values[2035] = Some(TermAction::Reduce(96));
                                values[2052] = Some(TermAction::Reduce(13));
                                values[2068] = Some(TermAction::Reduce(13));
                                values[2080] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2081] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[2083] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[2085] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[2088] = Some(
                                    TermAction::Shift(ShiftTarget::new(66, false)),
                                );
                                values[2089] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[2094] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[2101] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, false)),
                                );
                                values[2103] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, false)),
                                );
                                values[2108] = Some(
                                    TermAction::Shift(ShiftTarget::new(63, false)),
                                );
                                values[2109] = Some(
                                    TermAction::Shift(ShiftTarget::new(64, false)),
                                );
                                values[2120] = Some(TermAction::Reduce(96));
                                values[2129] = Some(TermAction::Reduce(96));
                                values[2142] = Some(
                                    TermAction::Shift(ShiftTarget::new(63, false)),
                                );
                                values[2143] = Some(
                                    TermAction::Shift(ShiftTarget::new(64, false)),
                                );
                                values[2154] = Some(TermAction::Reduce(96));
                                values[2163] = Some(TermAction::Reduce(96));
                                values[2176] = Some(
                                    TermAction::Shift(ShiftTarget::new(63, false)),
                                );
                                values[2177] = Some(
                                    TermAction::Shift(ShiftTarget::new(64, false)),
                                );
                                values[2188] = Some(TermAction::Reduce(96));
                                values[2197] = Some(TermAction::Reduce(96));
                                values[2222] = Some(TermAction::Reduce(16));
                                values[2231] = Some(TermAction::Reduce(16));
                                values[2238] = Some(TermAction::Reduce(16));
                                values[2242] = Some(TermAction::Reduce(16));
                                values[2244] = Some(TermAction::Reduce(95));
                                values[2245] = Some(TermAction::Reduce(95));
                                values[2256] = Some(TermAction::Reduce(95));
                                values[2257] = Some(
                                    TermAction::Shift(ShiftTarget::new(67, false)),
                                );
                                values[2262] = Some(TermAction::Reduce(95));
                                values[2263] = Some(TermAction::Reduce(95));
                                values[2265] = Some(TermAction::Reduce(95));
                                values[2272] = Some(TermAction::Reduce(95));
                                values[2276] = Some(TermAction::Reduce(95));
                                values[2292] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2293] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2312] = Some(TermAction::Reduce(93));
                                values[2313] = Some(TermAction::Reduce(93));
                                values[2324] = Some(TermAction::Reduce(93));
                                values[2326] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2327] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2330] = Some(TermAction::Reduce(93));
                                values[2331] = Some(TermAction::Reduce(93));
                                values[2333] = Some(TermAction::Reduce(93));
                                values[2340] = Some(TermAction::Reduce(93));
                                values[2344] = Some(TermAction::Reduce(93));
                                values[2346] = Some(TermAction::Reduce(96));
                                values[2347] = Some(TermAction::Reduce(96));
                                values[2358] = Some(TermAction::Reduce(96));
                                values[2364] = Some(
                                    TermAction::Shift(ShiftTarget::new(70, false)),
                                );
                                values[2365] = Some(
                                    TermAction::Shift(ShiftTarget::new(73, false)),
                                );
                                values[2367] = Some(TermAction::Reduce(96));
                                values[2374] = Some(TermAction::Reduce(96));
                                values[2378] = Some(TermAction::Reduce(96));
                                values[2390] = Some(
                                    TermAction::Shift(ShiftTarget::new(71, false)),
                                );
                                values[2391] = Some(
                                    TermAction::Shift(ShiftTarget::new(71, false)),
                                );
                                values[2394] = Some(TermAction::Reduce(96));
                                values[2395] = Some(TermAction::Reduce(96));
                                values[2428] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2429] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2448] = Some(TermAction::Reduce(38));
                                values[2449] = Some(TermAction::Reduce(38));
                                values[2460] = Some(TermAction::Reduce(38));
                                values[2462] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2463] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2469] = Some(TermAction::Reduce(38));
                                values[2476] = Some(TermAction::Reduce(38));
                                values[2480] = Some(TermAction::Reduce(38));
                                values[2492] = Some(
                                    TermAction::Shift(ShiftTarget::new(74, false)),
                                );
                                values[2493] = Some(
                                    TermAction::Shift(ShiftTarget::new(74, false)),
                                );
                                values[2496] = Some(TermAction::Reduce(96));
                                values[2497] = Some(TermAction::Reduce(96));
                                values[2530] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2531] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, false)),
                                );
                                values[2550] = Some(TermAction::Reduce(39));
                                values[2551] = Some(TermAction::Reduce(39));
                                values[2562] = Some(TermAction::Reduce(39));
                                values[2564] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2565] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[2571] = Some(TermAction::Reduce(39));
                                values[2578] = Some(TermAction::Reduce(39));
                                values[2582] = Some(TermAction::Reduce(39));
                                values[2584] = Some(TermAction::Reduce(32));
                                values[2585] = Some(TermAction::Reduce(32));
                                values[2596] = Some(TermAction::Reduce(32));
                                values[2605] = Some(TermAction::Reduce(32));
                                values[2612] = Some(TermAction::Reduce(32));
                                values[2616] = Some(TermAction::Reduce(32));
                                values[2630] = Some(
                                    TermAction::Shift(ShiftTarget::new(78, false)),
                                );
                                values[2639] = Some(
                                    TermAction::Shift(ShiftTarget::new(81, false)),
                                );
                                values[2652] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[2653] = Some(
                                    TermAction::Shift(ShiftTarget::new(3, false)),
                                );
                                values[2658] = Some(TermAction::Reduce(96));
                                values[2659] = Some(TermAction::Reduce(96));
                                values[2661] = Some(TermAction::Reduce(96));
                                values[2663] = Some(TermAction::Reduce(96));
                                values[2666] = Some(TermAction::Reduce(96));
                                values[2667] = Some(TermAction::Reduce(96));
                                values[2672] = Some(TermAction::Reduce(96));
                                values[2679] = Some(TermAction::Reduce(96));
                                values[2681] = Some(TermAction::Reduce(96));
                                values[2698] = Some(TermAction::Reduce(50));
                                values[2707] = Some(TermAction::Reduce(50));
                                values[2726] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[2727] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[2729] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[2731] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[2734] = Some(
                                    TermAction::Shift(ShiftTarget::new(66, false)),
                                );
                                values[2735] = Some(
                                    TermAction::Shift(ShiftTarget::new(21, false)),
                                );
                                values[2740] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[2747] = Some(
                                    TermAction::Shift(ShiftTarget::new(29, false)),
                                );
                                values[2749] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, false)),
                                );
                                values[2754] = Some(TermAction::Reduce(15));
                                values[2755] = Some(TermAction::Reduce(15));
                                values[2766] = Some(TermAction::Reduce(15));
                                values[2775] = Some(TermAction::Reduce(15));
                                values[2782] = Some(TermAction::Reduce(15));
                                values[2786] = Some(TermAction::Reduce(15));
                                values[2816] = Some(
                                    TermAction::Shift(ShiftTarget::new(83, false)),
                                );
                                values[2817] = Some(
                                    TermAction::Shift(ShiftTarget::new(42, false)),
                                );
                                values[2822] = Some(TermAction::Reduce(8));
                                values[2823] = Some(TermAction::Reduce(8));
                                values[2834] = Some(TermAction::Reduce(8));
                                values[2843] = Some(TermAction::Reduce(8));
                                values[2850] = Some(TermAction::Reduce(8));
                                values[2854] = Some(TermAction::Reduce(8));
                                values[2856] = Some(
                                    TermAction::Shift(ShiftTarget::new(85, false)),
                                );
                                values[2857] = Some(
                                    TermAction::Shift(ShiftTarget::new(86, false)),
                                );
                                values[2868] = Some(TermAction::Reduce(96));
                                values[2884] = Some(TermAction::Reduce(96));
                                values[2890] = Some(
                                    TermAction::Shift(ShiftTarget::new(85, false)),
                                );
                                values[2891] = Some(
                                    TermAction::Shift(ShiftTarget::new(86, false)),
                                );
                                values[2902] = Some(TermAction::Reduce(96));
                                values[2918] = Some(TermAction::Reduce(96));
                                values[2924] = Some(
                                    TermAction::Shift(ShiftTarget::new(85, false)),
                                );
                                values[2925] = Some(
                                    TermAction::Shift(ShiftTarget::new(86, false)),
                                );
                                values[2936] = Some(TermAction::Reduce(96));
                                values[2952] = Some(TermAction::Reduce(96));
                                values[2958] = Some(
                                    TermAction::Shift(ShiftTarget::new(88, false)),
                                );
                                values[2959] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, false)),
                                );
                                values[2990] = Some(TermAction::Reduce(96));
                                values[2992] = Some(
                                    TermAction::Shift(ShiftTarget::new(88, false)),
                                );
                                values[2993] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, false)),
                                );
                                values[3024] = Some(TermAction::Reduce(96));
                                values[3026] = Some(
                                    TermAction::Shift(ShiftTarget::new(88, false)),
                                );
                                values[3027] = Some(
                                    TermAction::Shift(ShiftTarget::new(89, false)),
                                );
                                values[3058] = Some(TermAction::Reduce(96));
                                values
                            },
                            spans: &[],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 2790usize];
                                values[31] = Some(ShiftTarget::new(6, true));
                                values[37] = Some(ShiftTarget::new(6, false));
                                values[46] = Some(ShiftTarget::new(8, true));
                                values[60] = Some(ShiftTarget::new(8, false));
                                values[77] = Some(ShiftTarget::new(5, true));
                                values[91] = Some(ShiftTarget::new(5, false));
                                values[108] = Some(ShiftTarget::new(4, true));
                                values[122] = Some(ShiftTarget::new(4, false));
                                values[249] = Some(ShiftTarget::new(87, true));
                                values[250] = Some(ShiftTarget::new(87, false));
                                values[253] = Some(ShiftTarget::new(87, false));
                                values[255] = Some(ShiftTarget::new(87, false));
                                values[259] = Some(ShiftTarget::new(87, false));
                                values[260] = Some(ShiftTarget::new(66, true));
                                values[264] = Some(ShiftTarget::new(87, false));
                                values[265] = Some(ShiftTarget::new(87, false));
                                values[266] = Some(ShiftTarget::new(87, false));
                                values[274] = Some(ShiftTarget::new(66, false));
                                values[491] = Some(ShiftTarget::new(20, true));
                                values[521] = Some(ShiftTarget::new(17, true));
                                values[522] = Some(ShiftTarget::new(19, true));
                                values[553] = Some(ShiftTarget::new(18, true));
                                values[676] = Some(ShiftTarget::new(22, true));
                                values[677] = Some(ShiftTarget::new(19, true));
                                values[708] = Some(ShiftTarget::new(18, true));
                                values[719] = Some(ShiftTarget::new(26, true));
                                values[728] = Some(ShiftTarget::new(27, true));
                                values[732] = Some(ShiftTarget::new(77, true));
                                values[742] = Some(ShiftTarget::new(27, false));
                                values[759] = Some(ShiftTarget::new(5, true));
                                values[773] = Some(ShiftTarget::new(5, false));
                                values[790] = Some(ShiftTarget::new(4, true));
                                values[804] = Some(ShiftTarget::new(4, false));
                                values[838] = Some(ShiftTarget::new(62, true));
                                values[839] = Some(ShiftTarget::new(62, false));
                                values[842] = Some(ShiftTarget::new(62, false));
                                values[844] = Some(ShiftTarget::new(62, false));
                                values[848] = Some(ShiftTarget::new(62, false));
                                values[849] = Some(ShiftTarget::new(66, true));
                                values[853] = Some(ShiftTarget::new(62, false));
                                values[854] = Some(ShiftTarget::new(62, false));
                                values[855] = Some(ShiftTarget::new(62, false));
                                values[863] = Some(ShiftTarget::new(66, false));
                                values[902] = Some(ShiftTarget::new(34, true));
                                values[903] = Some(ShiftTarget::new(36, true));
                                values[914] = Some(ShiftTarget::new(82, true));
                                values[928] = Some(ShiftTarget::new(82, false));
                                values[945] = Some(ShiftTarget::new(5, true));
                                values[959] = Some(ShiftTarget::new(5, false));
                                values[976] = Some(ShiftTarget::new(4, true));
                                values[990] = Some(ShiftTarget::new(4, false));
                                values[1150] = Some(ShiftTarget::new(40, true));
                                values[1151] = Some(ShiftTarget::new(36, true));
                                values[1162] = Some(ShiftTarget::new(41, true));
                                values[1176] = Some(ShiftTarget::new(41, false));
                                values[1193] = Some(ShiftTarget::new(5, true));
                                values[1207] = Some(ShiftTarget::new(5, false));
                                values[1224] = Some(ShiftTarget::new(4, true));
                                values[1238] = Some(ShiftTarget::new(4, false));
                                values[1278] = Some(ShiftTarget::new(55, true));
                                values[1310] = Some(ShiftTarget::new(50, true));
                                values[1322] = Some(ShiftTarget::new(51, true));
                                values[1323] = Some(ShiftTarget::new(53, true));
                                values[1324] = Some(ShiftTarget::new(50, false));
                                values[1342] = Some(ShiftTarget::new(49, true));
                                values[1374] = Some(ShiftTarget::new(45, true));
                                values[1387] = Some(ShiftTarget::new(45, false));
                                values[1388] = Some(ShiftTarget::new(45, false));
                                values[1390] = Some(ShiftTarget::new(45, false));
                                values[1405] = Some(ShiftTarget::new(46, true));
                                values[1418] = Some(ShiftTarget::new(46, false));
                                values[1419] = Some(ShiftTarget::new(46, false));
                                values[1421] = Some(ShiftTarget::new(46, false));
                                values[1436] = Some(ShiftTarget::new(47, true));
                                values[1449] = Some(ShiftTarget::new(47, false));
                                values[1450] = Some(ShiftTarget::new(47, false));
                                values[1452] = Some(ShiftTarget::new(47, false));
                                values[1467] = Some(ShiftTarget::new(48, true));
                                values[1480] = Some(ShiftTarget::new(48, false));
                                values[1481] = Some(ShiftTarget::new(48, false));
                                values[1483] = Some(ShiftTarget::new(48, false));
                                values[1589] = Some(ShiftTarget::new(52, true));
                                values[1603] = Some(ShiftTarget::new(52, false));
                                values[1720] = Some(ShiftTarget::new(58, true));
                                values[1734] = Some(ShiftTarget::new(58, false));
                                values[1751] = Some(ShiftTarget::new(5, true));
                                values[1765] = Some(ShiftTarget::new(5, false));
                                values[1782] = Some(ShiftTarget::new(4, true));
                                values[1796] = Some(ShiftTarget::new(4, false));
                                values[1835] = Some(ShiftTarget::new(60, true));
                                values[1844] = Some(ShiftTarget::new(61, true));
                                values[1858] = Some(ShiftTarget::new(61, false));
                                values[1892] = Some(ShiftTarget::new(84, true));
                                values[1893] = Some(ShiftTarget::new(84, false));
                                values[1896] = Some(ShiftTarget::new(84, false));
                                values[1898] = Some(ShiftTarget::new(84, false));
                                values[1902] = Some(ShiftTarget::new(84, false));
                                values[1903] = Some(ShiftTarget::new(66, true));
                                values[1907] = Some(ShiftTarget::new(84, false));
                                values[1908] = Some(ShiftTarget::new(84, false));
                                values[1909] = Some(ShiftTarget::new(84, false));
                                values[1917] = Some(ShiftTarget::new(66, false));
                                values[1937] = Some(ShiftTarget::new(65, true));
                                values[1951] = Some(ShiftTarget::new(65, false));
                                values[1968] = Some(ShiftTarget::new(5, true));
                                values[1982] = Some(ShiftTarget::new(5, false));
                                values[1999] = Some(ShiftTarget::new(4, true));
                                values[2013] = Some(ShiftTarget::new(4, false));
                                values[2073] = Some(ShiftTarget::new(69, false));
                                values[2074] = Some(ShiftTarget::new(69, true));
                                values[2102] = Some(ShiftTarget::new(68, true));
                                values[2103] = Some(ShiftTarget::new(19, true));
                                values[2134] = Some(ShiftTarget::new(18, true));
                                values[2152] = Some(ShiftTarget::new(76, true));
                                values[2168] = Some(ShiftTarget::new(76, false));
                                values[2184] = Some(ShiftTarget::new(71, true));
                                values[2199] = Some(ShiftTarget::new(71, false));
                                values[2226] = Some(ShiftTarget::new(72, true));
                                values[2227] = Some(ShiftTarget::new(19, true));
                                values[2258] = Some(ShiftTarget::new(18, true));
                                values[2277] = Some(ShiftTarget::new(74, true));
                                values[2292] = Some(ShiftTarget::new(74, false));
                                values[2319] = Some(ShiftTarget::new(75, true));
                                values[2320] = Some(ShiftTarget::new(19, true));
                                values[2351] = Some(ShiftTarget::new(18, true));
                                values[2424] = Some(ShiftTarget::new(79, true));
                                values[2433] = Some(ShiftTarget::new(80, true));
                                values[2447] = Some(ShiftTarget::new(80, false));
                                values[2481] = Some(ShiftTarget::new(62, true));
                                values[2482] = Some(ShiftTarget::new(62, false));
                                values[2485] = Some(ShiftTarget::new(62, false));
                                values[2487] = Some(ShiftTarget::new(62, false));
                                values[2491] = Some(ShiftTarget::new(62, false));
                                values[2492] = Some(ShiftTarget::new(66, true));
                                values[2496] = Some(ShiftTarget::new(62, false));
                                values[2497] = Some(ShiftTarget::new(62, false));
                                values[2498] = Some(ShiftTarget::new(62, false));
                                values[2506] = Some(ShiftTarget::new(66, false));
                                values[2549] = Some(ShiftTarget::new(55, true));
                                values[2619] = Some(ShiftTarget::new(65, true));
                                values[2633] = Some(ShiftTarget::new(65, false));
                                values[2650] = Some(ShiftTarget::new(5, true));
                                values[2664] = Some(ShiftTarget::new(5, false));
                                values[2681] = Some(ShiftTarget::new(4, true));
                                values[2695] = Some(ShiftTarget::new(4, false));
                                values[2712] = Some(ShiftTarget::new(65, true));
                                values[2726] = Some(ShiftTarget::new(65, false));
                                values[2743] = Some(ShiftTarget::new(5, true));
                                values[2757] = Some(ShiftTarget::new(5, false));
                                values[2774] = Some(ShiftTarget::new(4, true));
                                values[2788] = Some(ShiftTarget::new(4, false));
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
        