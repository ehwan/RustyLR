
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
///Alias of [`JsonDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type JsonContext = JsonDfsContext;
#[allow(non_camel_case_types, dead_code)]
pub type JsonDfsContext = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    Data,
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
pub type Tables = ::rusty_lr::parser::table::DirectDenseTables<
    TerminalClasses,
    NonTerminals,
    u8,
    u8,
    34usize,
    32usize,
>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr::parser::nondeterministic::ParseError<
    char,
    std::ops::Range<usize>,
    ::rusty_lr::DefaultReduceActionError,
    Vec<std::ops::Range<usize>>,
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
    std::cmp::Ord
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
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 34usize, "Terminal class index {} is out of bounds (max {})", value,
            34usize
        );
        unsafe { ::std::mem::transmute(value as usize) }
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
impl std::fmt::Display for TerminalClasses {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for TerminalClasses {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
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
    std::cmp::Ord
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
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 32usize, "Non-terminal index {} is out of bounds (max {})", value,
            32usize
        );
        unsafe { ::std::mem::transmute(value as usize) }
    }
}
impl std::fmt::Display for NonTerminals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for NonTerminals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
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
pub enum __RustyLRData {
    Empty,
}
pub type Data = __RustyLRData;
impl ::std::fmt::Debug for Data {
    fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
        match self {
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct JsonExtracter;
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data> for JsonExtracter {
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
    ///Object -> '{' error '}'
    #[inline]
    fn reduce_Object_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut Vec<std::ops::Range<usize>>,
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_location_error = if <Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            <std::ops::Range<
                usize,
            > as ::rusty_lr::Location>::new(::std::iter::empty(), 0)
        } else {
            __location_stack.pop().unwrap()
        };
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.truncate(__data_stack.len() - 3);
        {
            data.push(__rustylr_location_error.clone());
        };
        __data_stack.push(Self::Empty);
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
impl ::rusty_lr::parser::semantic_value::SemanticValue for Data {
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
    fn new_terminal(term: Self::Term) -> Self {
        Self::Empty
    }
    fn reduce_action(
        data_stack: &mut Vec<Self>,
        location_stack: &mut Vec<std::ops::Range<usize>>,
        push_data: bool,
        rule_index: usize,
        lookahead: &::rusty_lr::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), Self::ReduceActionError> {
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
                data_stack.push(Self::Empty);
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
                data_stack[new_len] = Self::Empty;
                Ok(())
            }
            8usize | 9usize | 12usize | 14usize | 15usize | 16usize | 31usize | 35usize
            | 37usize | 38usize | 49usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 3usize);
                }
                let new_len = data_stack.len() - 3usize;
                data_stack.truncate(new_len + 1);
                data_stack[new_len] = Self::Empty;
                Ok(())
            }
            45usize | 47usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 4usize);
                }
                let new_len = data_stack.len() - 4usize;
                data_stack.truncate(new_len + 1);
                data_stack[new_len] = Self::Empty;
                Ok(())
            }
            13usize | 27usize | 46usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 5usize);
                }
                let new_len = data_stack.len() - 5usize;
                data_stack.truncate(new_len + 1);
                data_stack[new_len] = Self::Empty;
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
/// A lightweight parser struct that references the static parser tables and production rules.
///
/// Since this struct only holds `'static` references to shared, read-only static parser tables,
/// it is extremely cheap to instantiate, copy, or clone, and takes very little space.
#[allow(unused_braces, unused_parens, unused_variables, non_snake_case, unused_mut)]
#[derive(Clone, Copy)]
pub struct Parser;
unsafe impl ::std::marker::Send for Parser {}
unsafe impl ::std::marker::Sync for Parser {}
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
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                static RULE_NAMES: &[u32] = &[
                    0, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 3, 3, 4, 5, 6, 7, 8, 8, 9, 9, 9, 9,
                    9, 9, 9, 9, 9, 10, 10, 10, 11, 12, 12, 12, 12, 13, 13, 13, 14, 14,
                    14, 15, 15, 15, 16, 17, 18, 19, 19, 20, 20, 21, 21, 22, 22, 23, 23,
                    23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23, 23,
                    23, 23, 23, 23, 23, 23, 23, 23, 24, 24, 25, 25, 25, 25, 25, 26, 26,
                    27, 27, 28, 29, 29, 30, 31,
                ];
                static RULE_LENGTHS: &[u32] = &[
                    1, 1, 1, 1, 1, 1, 1, 1, 3, 3, 3, 1, 3, 5, 3, 3, 3, 2, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 5, 1, 1, 1, 3, 1, 2, 2, 3, 1, 3, 3, 1, 1, 1, 1, 2, 2, 4,
                    5, 4, 1, 3, 1, 0, 1, 2, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2,
                    1, 1, 2, 1, 0, 0, 3,
                ];
                static SHIFT_TERM_DATA: &[u32] = &[
                    2147516449, 65536, 98305, 65536, 98305, 65536, 98305, 2147713056,
                    294918, 360455, 425993, 491531, 2293774, 688143, 753684, 1015835,
                    1441821, 655374, 524303, 622606, 622607, 589838, 589839, 622606,
                    622607, 589838, 589839, 65536, 98305, 294918, 360455, 425993, 491531,
                    2293774, 688143, 753684, 1015835, 1441821, 884748, 65536, 98305,
                    983061, 1048576, 1081345, 2148597791, 1048576, 1081345, 1048576,
                    1081345, 1146908, 1212444, 1277964, 1310720, 1343489, 1310720,
                    1343489, 1310720, 1343489, 1441821, 1703937, 1703939, 1703940,
                    1703941, 1703942, 1703943, 1703944, 1703945, 1703946, 1703947,
                    1703948, 1703949, 1703950, 1703951, 1703952, 1703953, 1703954,
                    1703955, 1703956, 1703957, 1703958, 1703959, 1703960, 1703961,
                    1703962, 1703963, 1703964, 1474590, 1671172, 1671173, 1671174,
                    1671175, 1671176, 1671177, 1507354, 1671197, 1671198, 1540101,
                    1540102, 1540110, 1540111, 1540113, 1540114, 1540115, 1540118,
                    1540119, 1572869, 1572870, 1572878, 1572879, 1572881, 1572882,
                    1572883, 1572886, 1572887, 1605637, 1605638, 1605646, 1605647,
                    1605649, 1605650, 1605651, 1605654, 1605655, 1638405, 1638406,
                    1638414, 1638415, 1638417, 1638418, 1638419, 1638422, 1638423,
                    1769473, 1769475, 1769476, 1769477, 1769478, 1769479, 1769480,
                    1769481, 1769482, 1769483, 1769484, 1769485, 1769486, 1769487,
                    1769488, 1769489, 1769490, 1769491, 1769492, 1769493, 1769494,
                    1769495, 1769496, 1769497, 1769498, 1769499, 1769500, 1474590,
                    1835037, 1900544, 1933313, 1900544, 1933313, 1900544, 1933313,
                    1998864, 65536, 98305, 294918, 360455, 425993, 491531, 2293774,
                    688143, 753684, 1015835, 1441821, 2129948, 1441821, 2195456, 2228225,
                    2195456, 2228225, 2195456, 2228225, 2326541, 622606, 622607, 589838,
                    589839, 2424850, 2523155, 2457610, 2457611, 622606, 622607, 589838,
                    589839, 2555914, 2555915, 622606, 622607, 589838, 589839, 2686976,
                    2719745, 2686976, 2719745, 2686976, 2719745, 2785280, 2818049,
                    2785280, 2818049, 2785280, 2818049,
                ];
                static SHIFT_TERM_OFFSETS: &[u32] = &[
                    0, 1, 3, 5, 7, 7, 7, 8, 8, 17, 17, 17, 17, 17, 17, 17, 19, 21, 23,
                    23, 23, 23, 25, 27, 29, 29, 38, 39, 41, 41, 42, 42, 45, 47, 49, 50,
                    50, 51, 51, 52, 54, 56, 58, 58, 59, 87, 96, 105, 114, 123, 132, 132,
                    132, 132, 160, 160, 161, 161, 163, 165, 167, 168, 170, 170, 179, 181,
                    181, 183, 185, 187, 187, 188, 190, 192, 194, 196, 198, 200, 202, 204,
                    206, 206, 208, 210, 212, 214, 216, 218,
                ];
                static SHIFT_NONTERM_DATA: &[u32] = &[
                    2147680256, 196614, 2147745807, 262174, 2147647503, 163870,
                    2147614735, 131102, 2150236161, 2752514, 2752517, 2752519, 2752523,
                    2149777420, 2752528, 2752529, 2752530, 2293787, 2148139035,
                    2148040730, 2148106267, 2148073499, 2148204570, 2148106267,
                    2148073499, 2148270086, 2148302863, 2148335635, 2148433940, 819230,
                    2150137857, 2654210, 2654213, 2654215, 2654219, 2149777420, 2654224,
                    2654225, 2654226, 2293787, 2148401158, 2148302863, 819230,
                    2148663299, 2148728836, 2149580815, 2097182, 2147647503, 163870,
                    2147614735, 131102, 2148859907, 2148728836, 2148892687, 1409054,
                    2147647503, 163870, 2147614735, 131102, 2149351431, 2149187592,
                    2149220373, 2149285910, 1703959, 2149154825, 2149023754, 1540120,
                    1540121, 1540123, 2149056522, 1572888, 1572889, 1572891, 2149089290,
                    1605656, 1605657, 1605659, 2149122058, 1638424, 1638425, 1638427,
                    2149253128, 1769495, 2149449743, 1966110, 2147647503, 163870,
                    2147614735, 131102, 2149515270, 2149548047, 2064414, 2149646337,
                    2162690, 2162693, 2162695, 2162699, 2149777420, 2162704, 2162705,
                    2162706, 2293787, 2149351431, 2149744655, 2261022, 2147647503,
                    163870, 2147614735, 131102, 2392092, 2149875741, 2149842970,
                    2148106267, 2148073499, 2150105101, 2621470, 2149941262, 2457630,
                    2149974042, 2148106267, 2148073499, 2150039566, 2555934, 2150072346,
                    2148106267, 2148073499, 2149744655, 2261022, 2147647503, 163870,
                    2147614735, 131102, 2149744655, 2261022, 2147647503, 163870,
                    2147614735, 131102,
                ];
                static SHIFT_NONTERM_OFFSETS: &[u32] = &[
                    0, 0, 4, 6, 8, 8, 8, 8, 8, 18, 18, 18, 18, 18, 18, 18, 19, 21, 22,
                    22, 22, 22, 24, 25, 30, 30, 40, 40, 43, 43, 43, 43, 47, 49, 51, 51,
                    51, 51, 51, 51, 55, 57, 59, 59, 60, 64, 65, 69, 73, 77, 81, 81, 81,
                    81, 83, 83, 83, 83, 85, 87, 89, 89, 92, 92, 102, 103, 103, 105, 107,
                    109, 109, 111, 113, 114, 116, 118, 120, 121, 123, 125, 126, 126, 128,
                    130, 132, 134, 136, 138,
                ];
                static REDUCE_DATA: &[u32] = &[
                    6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1,
                    97, 27, 1, 97, 29, 1, 97, 6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97,
                    14, 1, 97, 15, 1, 97, 20, 1, 97, 27, 1, 97, 29, 1, 97, 6, 1, 97, 7,
                    1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1, 97, 27, 1,
                    97, 29, 1, 97, 6, 1, 43, 7, 1, 43, 9, 1, 43, 11, 1, 43, 12, 1, 43,
                    14, 1, 43, 15, 1, 43, 16, 1, 43, 20, 1, 43, 21, 1, 43, 27, 1, 43, 28,
                    1, 43, 29, 1, 43, 32, 1, 43, 6, 1, 44, 7, 1, 44, 9, 1, 44, 11, 1, 44,
                    12, 1, 44, 14, 1, 44, 15, 1, 44, 16, 1, 44, 20, 1, 44, 21, 1, 44, 27,
                    1, 44, 28, 1, 44, 29, 1, 44, 32, 1, 44, 0, 1, 46, 1, 1, 46, 12, 1,
                    46, 21, 1, 46, 28, 1, 46, 32, 1, 46, 0, 1, 47, 1, 1, 47, 12, 1, 47,
                    21, 1, 47, 28, 1, 47, 32, 1, 47, 0, 1, 45, 1, 1, 45, 12, 1, 45, 21,
                    1, 45, 28, 1, 45, 32, 1, 45, 0, 1, 93, 1, 1, 93, 12, 1, 93, 13, 1,
                    93, 18, 1, 93, 19, 1, 93, 21, 1, 93, 28, 1, 93, 32, 1, 93, 0, 1, 35,
                    1, 1, 35, 12, 1, 35, 13, 1, 35, 18, 1, 35, 19, 1, 35, 21, 1, 35, 28,
                    1, 35, 32, 1, 35, 0, 1, 91, 1, 1, 91, 12, 1, 91, 13, 1, 91, 14, 1,
                    91, 15, 1, 91, 18, 1, 91, 19, 1, 91, 21, 1, 91, 28, 1, 91, 32, 1, 91,
                    0, 1, 90, 1, 1, 90, 12, 1, 90, 13, 1, 90, 14, 1, 90, 15, 1, 90, 18,
                    1, 90, 19, 1, 90, 21, 1, 90, 28, 1, 90, 32, 1, 90, 0, 1, 34, 1, 1,
                    34, 12, 1, 34, 13, 1, 34, 18, 1, 34, 19, 1, 34, 21, 1, 34, 28, 1, 34,
                    32, 1, 34, 0, 1, 93, 1, 1, 93, 12, 1, 93, 13, 1, 93, 18, 1, 93, 19,
                    1, 93, 21, 1, 93, 28, 1, 93, 32, 1, 93, 0, 1, 33, 1, 1, 33, 12, 1,
                    33, 13, 1, 33, 18, 1, 33, 19, 1, 33, 21, 1, 33, 28, 1, 33, 32, 1, 33,
                    6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1,
                    97, 21, 1, 51, 27, 1, 97, 29, 1, 97, 12, 1, 48, 21, 1, 48, 21, 1, 50,
                    6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97, 20, 1,
                    97, 27, 1, 97, 29, 1, 97, 12, 1, 49, 21, 1, 49, 0, 1, 14, 1, 1, 14,
                    12, 1, 14, 21, 1, 14, 28, 1, 14, 32, 1, 14, 28, 1, 97, 29, 1, 97, 28,
                    1, 97, 29, 1, 97, 28, 1, 97, 29, 1, 97, 0, 1, 10, 1, 1, 10, 12, 1,
                    10, 21, 1, 10, 28, 1, 10, 32, 1, 10, 0, 1, 9, 1, 1, 9, 12, 1, 9, 21,
                    1, 9, 28, 1, 9, 32, 1, 9, 28, 1, 11, 29, 1, 97, 29, 1, 97, 29, 1, 97,
                    28, 1, 12, 29, 1, 55, 1, 1, 27, 3, 1, 27, 4, 1, 27, 5, 1, 27, 6, 1,
                    27, 7, 1, 27, 8, 1, 27, 9, 1, 27, 10, 1, 27, 11, 1, 27, 12, 1, 27,
                    13, 1, 27, 14, 1, 27, 15, 1, 27, 16, 1, 27, 17, 1, 27, 18, 1, 27, 19,
                    1, 27, 20, 1, 27, 21, 1, 27, 22, 1, 27, 23, 1, 27, 24, 1, 27, 25, 1,
                    27, 26, 1, 27, 27, 1, 27, 28, 1, 27, 29, 1, 27, 30, 1, 27, 1, 1, 17,
                    3, 1, 17, 4, 1, 17, 5, 1, 17, 6, 1, 17, 7, 1, 17, 8, 1, 17, 9, 1, 17,
                    10, 1, 17, 11, 1, 17, 12, 1, 17, 13, 1, 17, 14, 1, 17, 15, 1, 17, 16,
                    1, 17, 17, 1, 17, 18, 1, 17, 19, 1, 17, 20, 1, 17, 21, 1, 17, 22, 1,
                    17, 23, 1, 17, 24, 1, 17, 25, 1, 17, 26, 1, 17, 27, 1, 17, 28, 1, 17,
                    29, 1, 17, 30, 1, 17, 1, 1, 52, 3, 1, 52, 4, 1, 52, 5, 1, 52, 6, 1,
                    52, 7, 1, 52, 8, 1, 52, 9, 1, 52, 10, 1, 52, 11, 1, 52, 12, 1, 52,
                    13, 1, 52, 14, 1, 52, 15, 1, 52, 16, 1, 52, 17, 1, 52, 18, 1, 52, 19,
                    1, 52, 20, 1, 52, 21, 1, 52, 22, 1, 52, 23, 1, 52, 24, 1, 52, 25, 1,
                    52, 26, 1, 52, 27, 1, 52, 28, 1, 52, 29, 1, 52, 30, 1, 52, 29, 1, 54,
                    1, 1, 53, 3, 1, 53, 4, 1, 53, 5, 1, 53, 6, 1, 53, 7, 1, 53, 8, 1, 53,
                    9, 1, 53, 10, 1, 53, 11, 1, 53, 12, 1, 53, 13, 1, 53, 14, 1, 53, 15,
                    1, 53, 16, 1, 53, 17, 1, 53, 18, 1, 53, 19, 1, 53, 20, 1, 53, 21, 1,
                    53, 22, 1, 53, 23, 1, 53, 24, 1, 53, 25, 1, 53, 26, 1, 53, 27, 1, 53,
                    28, 1, 53, 29, 1, 53, 30, 1, 53, 0, 1, 16, 1, 1, 16, 12, 1, 16, 16,
                    1, 16, 21, 1, 16, 28, 1, 16, 32, 1, 16, 16, 1, 97, 16, 1, 97, 16, 1,
                    97, 6, 1, 97, 7, 1, 97, 9, 1, 97, 11, 1, 97, 14, 1, 97, 15, 1, 97,
                    20, 1, 97, 27, 1, 97, 29, 1, 97, 12, 1, 13, 28, 1, 13, 0, 1, 8, 1, 1,
                    8, 12, 1, 8, 21, 1, 8, 28, 1, 8, 32, 1, 8, 12, 1, 97, 28, 1, 97, 12,
                    1, 97, 28, 1, 97, 12, 1, 97, 28, 1, 97, 12, 1, 15, 21, 1, 15, 28, 1,
                    15, 32, 1, 15, 0, 1, 96, 1, 1, 96, 12, 1, 96, 18, 1, 96, 19, 1, 96,
                    21, 1, 96, 28, 1, 96, 32, 1, 96, 0, 1, 94, 1, 1, 94, 12, 1, 94, 18,
                    1, 94, 19, 1, 94, 21, 1, 94, 28, 1, 94, 32, 1, 94, 0, 1, 97, 1, 1,
                    97, 12, 1, 97, 21, 1, 97, 28, 1, 97, 32, 1, 97, 14, 1, 97, 15, 1, 97,
                    0, 1, 37, 1, 1, 37, 12, 1, 37, 21, 1, 37, 28, 1, 37, 32, 1, 37, 14,
                    1, 97, 15, 1, 97, 0, 1, 38, 1, 1, 38, 12, 1, 38, 21, 1, 38, 28, 1,
                    38, 32, 1, 38, 0, 1, 31, 1, 1, 31, 12, 1, 31, 21, 1, 31, 28, 1, 31,
                    32, 1, 31, 12, 1, 97, 21, 1, 97, 12, 1, 97, 21, 1, 97, 12, 1, 97, 21,
                    1, 97, 32, 1, 97, 32, 1, 97, 32, 1, 97,
                ];
                static REDUCE_OFFSETS: &[u32] = &[
                    0, 0, 27, 54, 81, 123, 165, 165, 165, 165, 165, 183, 183, 201, 201,
                    219, 219, 246, 273, 306, 339, 366, 393, 420, 450, 456, 456, 459, 486,
                    492, 492, 510, 516, 522, 528, 528, 546, 546, 564, 567, 570, 573, 576,
                    579, 579, 582, 582, 582, 582, 582, 582, 669, 756, 843, 846, 933, 933,
                    954, 957, 960, 963, 963, 990, 996, 996, 996, 1014, 1020, 1026, 1032,
                    1044, 1068, 1068, 1092, 1110, 1116, 1116, 1134, 1140, 1140, 1158,
                    1176, 1182, 1188, 1194, 1197, 1200, 1203,
                ];
                let num_rules = 99usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(RULE_NAMES[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: RULE_LENGTHS[i] as usize,
                        });
                }
                let num_states = 87usize;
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
                                ::rusty_lr::parser::table::IntermediateShift::new(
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
                                ::rusty_lr::parser::table::IntermediateShift::new(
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
                    let intermediate = ::rusty_lr::parser::state::IntermediateState {
                        shift_goto_map_term,
                        shift_goto_map_nonterm,
                        reduce_map,
                        shift_first_terms,
                        chain: None,
                        ruleset: Vec::new(),
                    };
                    state_rows.push(intermediate);
                }
                static CHAIN_STATE_META: &[u16] = &[9, 10, 4, 11, 12, 3, 13, 14, 3];
                static CHAIN_STEPS: &[u16] = &[22, 24, 25, 19, 26, 24, 24, 8, 26, 19];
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
                    state_rows[state_idx].chain = Some(::rusty_lr::parser::state::IntermediateChain {
                        steps,
                        target,
                    });
                }
                ::rusty_lr::parser::table::IntermediateTables {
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
        