
// ================================User Codes Begin================================

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 9
# of states: 25

0: Digit -> '0'
1: Digit -> ['1', '2', ..., '6'-'9']
2: Number -> ' '* Digit+ ' '*
3: P -> Number
4: P -> ' '* '(' E ')' ' '*
5: E -> E '+' E
6: E -> E '*' E
7: E -> ' '* '-' E
8: E -> P
9: ' '+ -> ' '
10: ' '+ -> ' '+ ' '
11: ' '* -> ' '+
12: ' '* ->
13: Digit+ -> Digit
14: Digit+ -> Digit+ Digit
15: Digit+ -> Digit+
16: Augmented -> VirtualStart(0) E eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
/**Parse `E` from an iterator of `char` tokens or a `&str`.

`EContext::new(data).parse(input)` returns the first successful `(value, userdata)` pair or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `f32`
- **User data** `i32`
- **Location** `::rusty_lr::DefaultLocation`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. If the user data implements `Default`, `default()` also works. `new_in(data, allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
#[allow(non_camel_case_types, dead_code)]
pub type EContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = EDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
///Depth-first context for [`EContext`]. The allocator can be a borrowed handle.
pub type EDfsContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    __Data<__RustyLRAllocator>,
    EExtracter,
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

At a failing position, `term()` identifies the `char` token or EOF. `location()` borrows the location of type `::rusty_lr::DefaultLocation`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr::DefaultReduceActionError`. Each entry in `branch_errors` owns user data of type `i32`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    char,
    ::rusty_lr::DefaultLocation,
    ::rusty_lr::DefaultReduceActionError,
    i32,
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
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 12usize, "Terminal class index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::rusty_lr::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = char;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::TermClass0 => "' '",
            TerminalClasses::TermClass1 => "<Others>",
            TerminalClasses::TermClass2 => "'('",
            TerminalClasses::TermClass3 => "')'",
            TerminalClasses::TermClass4 => "'-'",
            TerminalClasses::TermClass5 => "'0'",
            TerminalClasses::TermClass6 => "['1', '2', ..., '6'-'9']",
            TerminalClasses::TermClass7 => "'*'",
            TerminalClasses::TermClass8 => "'+'",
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
            1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8,
            1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8,
            1u8, 1u8, 0u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 2u8, 3u8, 7u8, 8u8, 1u8,
            4u8, 1u8, 1u8, 5u8, 6u8, 6u8, 6u8, 6u8, 6u8, 6u8, 6u8, 6u8, 6u8, 1u8, 1u8,
            1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8,
            1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8,
            1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8,
            1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8,
            1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8, 1u8,
        ];
        let code = *terminal as u32;
        if code < 128 {
            Self::from_usize(ASCII_TO_CLASS[code as usize] as usize)
        } else {
            TerminalClasses::TermClass1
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
    Digit,
    Number,
    P,
    E,
    __LiteralChar0PlusInner5,
    __LiteralChar0Star6,
    _DigitPlusInner8,
    _DigitPlus9,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 9usize, "Non-terminal index out of bounds");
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
            NonTerminals::Digit => "Digit",
            NonTerminals::Number => "Number",
            NonTerminals::P => "P",
            NonTerminals::E => "E",
            NonTerminals::__LiteralChar0PlusInner5 => "' '+",
            NonTerminals::__LiteralChar0Star6 => "' '*",
            NonTerminals::_DigitPlusInner8 => "Digit+",
            NonTerminals::_DigitPlus9 => "Digit+",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Digit => None,
            NonTerminals::Number => None,
            NonTerminals::P => None,
            NonTerminals::E => None,
            NonTerminals::__LiteralChar0PlusInner5 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__LiteralChar0Star6 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_DigitPlusInner8 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_DigitPlus9 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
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
pub enum __RustyLRData<
    __RustyLRAllocator,
    __RustyLRData0,
    __RustyLRData1,
    __RustyLRData2,
    __RustyLRData3,
> {
    __Allocator(
        ::core::convert::Infallible,
        ::core::marker::PhantomData<__RustyLRAllocator>,
    ),
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    __variant2(__RustyLRData2),
    __variant3(__RustyLRData3),
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<
    __RustyLRAllocator,
    char,
    i32,
    f32,
    Vec<char, __RustyLRAllocator>,
>;
pub type Data = __Data<::rusty_lr::__prelude::Global>;
impl<__RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy> ::core::fmt::Debug
for __Data<__RustyLRAllocator> {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        match self {
            Self::__Allocator(never, _) => match *never {}
            Self::__terminals(..) => f.write_str(stringify!(__terminals)),
            Self::__variant1(..) => f.write_str(stringify!(__variant1)),
            Self::__variant2(..) => f.write_str(stringify!(__variant2)),
            Self::__variant3(..) => f.write_str(stringify!(__variant3)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct EExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for EExtracter {
    type StartType = f32;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: __Data<__RustyLRAllocator>) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            __Data::<__RustyLRAllocator>::__variant2(val) => Some(val),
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
    fn __take__terminals<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> char {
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
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> i32 {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant1(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant2<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> f32 {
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
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Vec<char, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant3(value) = slot else { unreachable!() };
        value
    }
    ///Digit -> '0'
    #[inline]
    fn reduce_Digit_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ '0' })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__terminals(__res);
        Ok(())
    }
    ///Number -> ' '* Digit+ ' '*
    #[inline]
    fn reduce_Number_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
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
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut Digit = Self::__take__variant3::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ Digit.into_iter().collect::<String>().parse().unwrap() })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///P -> Number
    #[inline]
    fn reduce_P_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut Number = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ Number as f32 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///P -> ' '* '(' E ')' ' '*
    #[inline]
    fn reduce_P_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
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
        __data_stack.truncate(__data_stack.len() - 2);
        let mut E = Self::__take__variant2::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = E;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///E -> E '+' E
    #[inline]
    fn reduce_E_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut e2 = Self::__take__variant2::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut E = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                *data += 1;
                println!("{:?} '+' {:?}", E, e2);
                E + e2
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///E -> E '*' E
    #[inline]
    fn reduce_E_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut e2 = Self::__take__variant2::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut E = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                *data += 1;
                println!("{:?} '*' {:?}", E, e2);
                E * e2
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///E -> ' '* '-' E
    #[inline]
    fn reduce_E_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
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
        let mut E = Self::__take__variant2::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ -E })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///Digit+ -> Digit
    #[inline]
    fn reduce__DigitPlusInner8_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Digit+ -> Digit+ Digit
    #[inline]
    fn reduce__DigitPlusInner8_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<char>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__terminals::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant3(__rustylr_items) => __rustylr_items.push_value(A)?,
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
                Self::__terminals(__value) => {
                    Self::__terminals(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant1(__value) => {
                    Self::__variant1(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant2(__value) => {
                    Self::__variant2(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant3(__value) => {
                    Self::__variant3(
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
    type UserData = i32;
    ::rusty_lr::__rusty_lr_spare_stack!(
        Data, < Parser as ::rusty_lr::parser::Parser > ::StateIndex
    );
    const HAS_BYTE_RUNS: bool = true;
    #[inline(always)]
    fn skip_ignored<T: ::rusty_lr::parser::input::BatchInput>(
        state: usize,
        input: &mut T,
    ) -> usize {
        match state {
            6usize => input.skip_run(&[(32u8, 32u8)]),
            _ => 0,
        }
    }
    const COMPILED_BATCH: bool = true;
    #[inline(always)]
    #[allow(unreachable_code, unused_assignments)]
    fn compiled_batch<
        I: ::rusty_lr::parser::table::Index,
        T: ::rusty_lr::parser::input::BatchInput<
                Item = (Self::Term, Self::Location, usize),
            >,
    >(
        cursor: ::rusty_lr::parser::semantic_value::BinaryRun<'_, Self, I, T>,
        values: &mut Vec<Self, __RustyLRAllocator>,
        loc: &mut Vec<Self::Location, __RustyLRAllocator>,
        offset: &mut u16,
    ) -> Result<(), ::rusty_lr::parser::Failure<(usize, Self::ReduceActionError)>> {
        let ::rusty_lr::parser::semantic_value::BinaryRun {
            states,
            tables,
            user,
            input,
            consumed,
            look,
        } = cursor;
        let mut state = states.last().unwrap().into_usize();
        let mut current = look.take();
        if state == 19usize
            && matches!(
                current.as_ref(), Some((::rusty_lr::TerminalSymbol::Terminal(_), _, key))
                if matches!(* key, 6usize)
            )
        {
            let (term, l, class) = current.take().unwrap();
            let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                ::core::iter::empty(),
                0,
            );
            if let Err(e) = Self::reduce_action(
                values,
                loc,
                true,
                14usize,
                &term,
                user,
                &mut reduced,
            ) {
                let base = states[states.len() - 3].into_usize();
                *look = Some((term, l, class));
                return Err(e.at(base));
            }
            let ::rusty_lr::TerminalSymbol::Terminal(t) = term else { unreachable!() };
            values.push_value(Self::new_terminal(t, *values.allocator())?)?;
            *consumed += 1;
            current = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
        }
        while let Some((term, l, class)) = current {
            loop {
                state = match state {
                    1usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
                                break;
                            }
                            2usize | 4usize | 5usize | 6usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32775usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    12usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    2usize => {
                        match class {
                            3usize | 7usize | 8usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 2usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    3usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    3usize => {
                        match class {
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(22usize))?;
                                state = 22usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    4usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
                                break;
                            }
                            2usize | 4usize | 5usize | 6usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32775usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    12usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    5usize => {
                        match class {
                            3usize | 7usize | 8usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 3usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    6usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    6usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.truncate(states.len() - 0u8 as usize);
                                values.truncate(values.len() - 0u8 as usize);
                                *consumed += Self::skip_ignored(6usize, input);
                                state = 6usize;
                                break;
                            }
                            2usize | 3usize | 4usize | 5usize | 6usize | 7usize
                            | 8usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 5usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    11usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    7usize => {
                        match class {
                            2usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(8usize))?;
                                state = 8usize;
                                break;
                            }
                            4usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(14usize))?;
                                state = 14usize;
                                break;
                            }
                            5usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(16usize))?;
                                state = 16usize;
                                break;
                            }
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(17usize))?;
                                state = 17usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    8usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
                                break;
                            }
                            2usize | 4usize | 5usize | 6usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32775usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    12usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    9usize => {
                        match class {
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(10usize))?;
                                state = 10usize;
                                break;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(12usize))?;
                                state = 12usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    10usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
                                break;
                            }
                            3usize | 7usize | 8usize => {
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    32779usize & 0x8000 != 0,
                                    12usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    let origin = states[states.len() - 0usize - 1].into_usize();
                                    *look = Some((term, l, class));
                                    return Err(e.at(origin));
                                }
                                let depth = states.len() - 4usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 2usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    4usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    11usize => {
                        match class {
                            3usize | 7usize | 8usize => {
                                let depth = states.len() - 5usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 2usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    4usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    12usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
                                break;
                            }
                            2usize | 4usize | 5usize | 6usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32775usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    12usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    13usize => {
                        match class {
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            3usize | 8usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 3usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    5usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    14usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
                                break;
                            }
                            2usize | 4usize | 5usize | 6usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32775usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    12usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    15usize => {
                        match class {
                            3usize | 7usize | 8usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 3usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    7usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    16usize => {
                        match class {
                            0usize | 3usize | 5usize | 6usize | 7usize | 8usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 7usize {
                                    32785usize
                                } else {
                                    32787usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    0usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    17usize => {
                        match class {
                            0usize | 3usize | 5usize | 6usize | 7usize | 8usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32786usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    13usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    18usize => {
                        match class {
                            5usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(16usize))?;
                                state = 16usize;
                                break;
                            }
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                let mut t = t;
                                let (__bytes, _) = input.take_run(&[(49u8, 57u8)], None);
                                for next in ::core::str::from_utf8(__bytes).unwrap().chars()
                                {
                                    values
                                        .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                    *consumed += 1;
                                    let term = ::rusty_lr::TerminalSymbol::Terminal(next);
                                    let base = states[states.len() - 2].into_usize();
                                    let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                        ::core::iter::empty(),
                                        0,
                                    );
                                    if let Err(e) = Self::reduce_action(
                                        values,
                                        loc,
                                        true,
                                        14usize,
                                        &term,
                                        user,
                                        &mut reduced,
                                    ) {
                                        *look = Some((term, l, class));
                                        return Err(e.at(base));
                                    }
                                    t = next;
                                }
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(19usize))?;
                                state = 19usize;
                                break;
                            }
                            0usize | 3usize | 7usize | 8usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32788usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    15usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    19usize => {
                        match class {
                            0usize | 3usize | 5usize | 6usize | 7usize | 8usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32786usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    14usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    20usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
                                break;
                            }
                            3usize | 7usize | 8usize => {
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    32789usize & 0x8000 != 0,
                                    12usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    let origin = states[states.len() - 0usize - 1].into_usize();
                                    *look = Some((term, l, class));
                                    return Err(e.at(origin));
                                }
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32770usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    2usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    21usize => {
                        match class {
                            3usize | 7usize | 8usize => {
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    32770usize & 0x8000 != 0,
                                    2usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    let origin = states[states.len() - 3usize - 1].into_usize();
                                    *look = Some((term, l, class));
                                    return Err(e.at(origin));
                                }
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 2usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    3usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    22usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
                                break;
                            }
                            2usize | 4usize | 5usize | 6usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32775usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    12usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states.push_value(I::from_usize_unchecked(dest))?;
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    23usize => {
                        match class {
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            8usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = tables.gotos[base * tables.goto_width + 3usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    5usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states.truncate(depth + 1);
                                dest
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    _ => {
                        *look = Some((term, l, class));
                        return Ok(());
                    }
                };
            }
            *consumed += 1;
            current = input
                .next()
                .map(|(t, l, c)| (::rusty_lr::TerminalSymbol::Terminal(t), l, c));
        }
        Ok(())
    }
    type Location = ::rusty_lr::DefaultLocation;
    const ELIDE_NOOP_LOCATION_STACK: bool = <::rusty_lr::DefaultLocation as ::rusty_lr::Location>::IS_NOOP;
    const HAS_SHARED_REDUCTIONS: bool = false;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(
        term: Self::Term,
        allocator: Self::Allocator,
    ) -> ::rusty_lr::parser::allocation::AllocResult<Self> {
        Ok(Self::__terminals(term))
    }
    #[inline(always)]
    fn reduce_action(
        data_stack: &mut Vec<Self, __RustyLRAllocator>,
        location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        push_data: bool,
        rule_index: usize,
        lookahead: &::rusty_lr::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), ::rusty_lr::parser::Failure<Self::ReduceActionError>> {
        match rule_index {
            0usize => {
                Self::reduce_Digit_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_Number_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::reduce_P_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_P_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_E_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_E_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_E_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce__DigitPlusInner8_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce__DigitPlusInner8_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            15usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            12usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            11usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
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
    const HAS_LIST_FOLDS: bool = true;
    #[inline(always)]
    fn planned_list_fold(rule_index: usize) -> ::rusty_lr::parser::table::FoldAction {
        match rule_index {
            13usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777229u32),
            14usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554446u32),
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
            13usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant3(__res);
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
            14usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant3(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
        Ok(())
    }
}
::rusty_lr::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (char, "char", false, & ["%tokentype",
    "Digit"]), (i32, "i32", false, & ["Number"]), (f32, "f32", false, & ["E", "P"]), (Vec
    < char, __RustyLRAllocator >, "Vec<char, $allocator>", false, & ["Digit+"])
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr::parser::table::PackedActions<u8, 12usize, 9usize>,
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
        rule_names: &[0, 0, 1, 2, 2, 3, 3, 3, 3, 4, 4, 5, 5, 6, 6, 7, 8],
        rule_lengths: &[1, 1, 3, 1, 5, 3, 3, 3, 1, 1, 2, 1, 0, 1, 2, 1, 3],
        shift_term_data: &[
            2147516427, 196608, 131079, 720904, 2148270090, 196608, 196608, 262146,
            458756, 524293, 2148040710, 196608, 327683, 131079, 393224, 196608, 196608,
            131079, 196608, 524293, 2148106246, 196608, 196608, 131079,
        ],
        shift_term_offsets: &[
            0, 1, 2, 2, 5, 6, 6, 7, 11, 12, 15, 16, 16, 17, 18, 19, 19, 19, 19, 21, 21,
            22, 22, 23, 24, 24,
        ],
        shift_term_folds: &[
            1, 67108873, 5, 67108873, 6, 50331658, 11, 67108873, 15, 67108873, 16,
            67108873, 18, 67108873, 21, 67108873, 22, 67108873,
        ],
        shift_nonterm_data: &[
            2147549185, 2147581954, 2147581955, 2147680260, 2147713029, 2147549185,
            2147647490, 2147647491, 2147680260, 2147713029, 2148040704, 2148073478,
            2148139015, 2147549185, 2147778562, 2147778563, 2147680260, 2147713029,
            2147680260, 2147844101, 2147549185, 2147909634, 2147909635, 2147680260,
            2147713029, 2147549185, 2147975170, 2147975171, 2147680260, 2147713029,
            2148106240, 2147680260, 2148171781, 2147549185, 2148237314, 2148237315,
            2147680260, 2147713029,
        ],
        shift_nonterm_offsets: &[
            0, 0, 5, 5, 5, 10, 10, 10, 13, 18, 18, 20, 20, 25, 25, 30, 30, 30, 30, 31,
            31, 33, 33, 38, 38, 38,
        ],
        reduce_data: &[
            2, 1, 12, 4, 1, 12, 5, 1, 12, 6, 1, 12, 3, 1, 3, 7, 1, 3, 8, 1, 3, 10, 1, 3,
            2, 1, 12, 4, 1, 12, 5, 1, 12, 6, 1, 12, 3, 1, 6, 7, 1, 6, 8, 1, 6, 10, 1, 6,
            2, 1, 11, 3, 1, 11, 4, 1, 11, 5, 1, 11, 6, 1, 11, 7, 1, 11, 8, 1, 11, 10, 1,
            11, 2, 1, 12, 4, 1, 12, 5, 1, 12, 6, 1, 12, 3, 1, 12, 7, 1, 12, 8, 1, 12, 10,
            1, 12, 3, 1, 4, 7, 1, 4, 8, 1, 4, 10, 1, 4, 2, 1, 12, 4, 1, 12, 5, 1, 12, 6,
            1, 12, 3, 1, 5, 8, 1, 5, 2, 1, 12, 4, 1, 12, 5, 1, 12, 6, 1, 12, 3, 1, 7, 7,
            1, 7, 8, 1, 7, 10, 1, 7, 0, 1, 0, 3, 1, 0, 5, 1, 0, 6, 1, 0, 7, 1, 0, 8, 1,
            0, 10, 1, 0, 0, 1, 13, 3, 1, 13, 5, 1, 13, 6, 1, 13, 7, 1, 13, 8, 1, 13, 10,
            1, 13, 0, 1, 15, 3, 1, 15, 7, 1, 15, 8, 1, 15, 10, 1, 15, 0, 1, 14, 3, 1, 14,
            5, 1, 14, 6, 1, 14, 7, 1, 14, 8, 1, 14, 10, 1, 14, 3, 1, 12, 7, 1, 12, 8, 1,
            12, 10, 1, 12, 3, 1, 2, 7, 1, 2, 8, 1, 2, 10, 1, 2, 2, 1, 12, 4, 1, 12, 5, 1,
            12, 6, 1, 12, 8, 1, 5, 10, 1, 5,
        ],
        reduce_offsets: &[
            0, 0, 12, 24, 24, 36, 48, 72, 72, 84, 84, 96, 108, 120, 126, 138, 150, 171,
            192, 207, 228, 240, 252, 264, 270, 270,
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
    const ERROR_USED: bool = false;
    const HAS_CONFLICTS: bool = false;
    const HAS_CHAINS: bool = false;
    const HAS_TERMINAL_FOLDS: bool = true;
    #[inline(always)]
    fn default_reduction(state: usize, class: Self::TermClass) -> Option<usize> {
        static MASKS: [u64; 25usize] = [
            0u64, 0u64, 1416u64, 0u64, 0u64, 1416u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            1416u64, 0u64, 0u64, 0u64, 1416u64, 1513u64, 1513u64, 0u64, 1513u64, 0u64,
            1416u64, 0u64, 0u64, 0u64,
        ];
        static RULES: [u16; 25usize] = [
            0u16, 0u16, 4u16, 0u16, 0u16, 7u16, 0u16, 0u16, 0u16, 0u16, 0u16, 5u16, 0u16,
            0u16, 0u16, 8u16, 1u16, 14u16, 0u16, 15u16, 0u16, 3u16, 0u16, 0u16, 0u16,
        ];
        let rule = RULES[state];
        if rule == 0 {
            return None;
        }
        let t = class as usize;
        if MASKS[state * 1usize + t / 64] & (1 << (t % 64)) != 0 {
            Some((rule - 1) as usize)
        } else {
            None
        }
    }
    const DIRECT: Option<::rusty_lr::parser::table::DirectTables> = {
        static ACTIONS: [u32; 300usize] = Parser::__ROWS.actions::<300usize>(12usize);
        static GOTOS: [u16; 225usize] = Parser::__ROWS.gotos::<225usize>(9usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 12usize,
            goto_width: 9usize,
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
            }; 17usize];
            let mut i = 0;
            while i < 17usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 25usize];
            states[24usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[];
            const STEPS: &[u16] = &[];
            let mut steps = [ChainStep {
                expected: TerminalClasses::from_usize(0),
                target: ShiftTarget::new(0, false),
                next_offset: 0,
            }; 0usize];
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
                actions: ::rusty_lr::parser::table::PackedActions {
                    direct: <Parser as ::rusty_lr::parser::Parser>::DIRECT.unwrap(),
                    rule_ids: &{
                        let mut ids = [0; 17usize];
                        let mut i = 0;
                        while i < 17usize {
                            ids[i] = i as u8;
                            i += 1;
                        }
                        ids
                    },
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
        