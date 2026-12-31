
// ================================User Codes Begin================================

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 9
# of states: 30

0: Number -> 32u8* Digit+ 32u8*
1: Expr -> Number
2: Expr -> 32u8* b'(' Expr b')' 32u8*
3: Expr -> Expr b'+' Expr
4: Expr -> Expr b'-' Expr
5: Expr -> Expr b'*' Expr
6: Expr -> Expr b'/' Expr
7: Expr -> 32u8* b'-' Expr
8: 32u8+ -> b' '
9: 32u8+ -> 32u8+ b' '
10: 32u8* -> 32u8+
11: 32u8* ->
12: Digit+ -> [b'0'-b'9']
13: Digit+ -> Digit+ [b'0'-b'9']
14: Digit+ -> Digit+
15: Augmented -> VirtualStart(0) Expr eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
/**Parse `Expr` from an iterator of `u8` tokens, a `&[u8]` or a `&str` (UTF-8 bytes).

`ExprContext::new(()).parse(input)` returns the first successful `(value, userdata)` pair or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `i64`
- **User data** `()`
- **Location** `std::ops::Range<usize>`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. If the user data implements `Default`, `default()` also works. `new_in((), allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
#[allow(non_camel_case_types, dead_code)]
pub type ExprContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ExprDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
///Depth-first context for [`ExprContext`]. The allocator can be a borrowed handle.
pub type ExprDfsContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    __Data<__RustyLRAllocator>,
    ExprExtracter,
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

At a failing position, `term()` identifies the `u8` token or EOF. `location()` borrows the location of type `std::ops::Range<usize>`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr::DefaultReduceActionError`. Each entry in `branch_errors` owns user data of type `()`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    u8,
    std::ops::Range<usize>,
    ::rusty_lr::DefaultReduceActionError,
    (),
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
    type Term = u8;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::TermClass0 => "b' '",
            TerminalClasses::TermClass1 => "b'('",
            TerminalClasses::TermClass2 => "b')'",
            TerminalClasses::TermClass3 => "b'*'",
            TerminalClasses::TermClass4 => "b'+'",
            TerminalClasses::TermClass5 => "b'-'",
            TerminalClasses::TermClass6 => "b'/'",
            TerminalClasses::TermClass7 => "[b'0'-b'9']",
            TerminalClasses::TermClass8 => "<Others>",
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
        static BYTE_TO_CLASS: [u8; 256] = [
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 0u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 1u8, 2u8, 3u8, 4u8, 8u8,
            5u8, 8u8, 6u8, 7u8, 7u8, 7u8, 7u8, 7u8, 7u8, 7u8, 7u8, 7u8, 7u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8, 8u8,
            8u8,
        ];
        Self::from_usize(BYTE_TO_CLASS[*terminal as usize] as usize)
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
    Number,
    Expr,
    __LiteralByte0Plus4,
    __LiteralByte0Star5,
    _DigitPlusInner6,
    _DigitPlus7,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 7usize, "Non-terminal index out of bounds");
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
            NonTerminals::Number => "Number",
            NonTerminals::Expr => "Expr",
            NonTerminals::__LiteralByte0Plus4 => "32u8+",
            NonTerminals::__LiteralByte0Star5 => "32u8*",
            NonTerminals::_DigitPlusInner6 => "Digit+",
            NonTerminals::_DigitPlus7 => "Digit+",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Number => None,
            NonTerminals::Expr => None,
            NonTerminals::__LiteralByte0Plus4 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__LiteralByte0Star5 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_DigitPlusInner6 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_DigitPlus7 => {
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
pub enum __RustyLRData<__RustyLRAllocator, __RustyLRData0, __RustyLRData1> {
    __Allocator(
        ::core::convert::Infallible,
        ::core::marker::PhantomData<__RustyLRAllocator>,
    ),
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<__RustyLRAllocator, u8, i64>;
pub type Data = __Data<::rusty_lr::__prelude::Global>;
impl<__RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy> ::core::fmt::Debug
for __Data<__RustyLRAllocator> {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        match self {
            Self::__Allocator(never, _) => match *never {}
            Self::__terminals(..) => f.write_str(stringify!(__terminals)),
            Self::__variant1(..) => f.write_str(stringify!(__variant1)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct ExprExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for ExprExtracter {
    type StartType = i64;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: __Data<__RustyLRAllocator>) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            __Data::<__RustyLRAllocator>::__variant1(val) => Some(val),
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
    fn custom_reduce_action_0(
        mut d: u8,
        __rustylr_allocator: __RustyLRAllocator,
        data: &mut (),
    ) -> Result<u8, ::rusty_lr::DefaultReduceActionError> {
        Ok({ d - b'0' })
    }
    #[inline(always)]
    fn __take__terminals<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> u8 {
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
    ) -> i64 {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant1(value) = slot else { unreachable!() };
        value
    }
    ///Number -> 32u8* Digit+ 32u8*
    #[inline]
    fn reduce_Number_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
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
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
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
        let mut ds = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ ds })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Number
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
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
        let mut n = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                n.wrapping_add(
                    (__rustylr_location0.end - __rustylr_location0.start) as i64,
                )
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> 32u8* b'(' Expr b')' 32u8*
    #[inline]
    fn reduce_Expr_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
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
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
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
        let mut e = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = e;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr b'+' Expr
    #[inline]
    fn reduce_Expr_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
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
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr b'-' Expr
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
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
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_sub(b) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr b'*' Expr
    #[inline]
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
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
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_mul(b) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr b'/' Expr
    #[inline]
    fn reduce_Expr_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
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
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ if b == 0 { a } else { a.wrapping_div(b) } })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> 32u8* b'-' Expr
    #[inline]
    fn reduce_Expr_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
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
        let mut e = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ e.wrapping_neg() })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Digit+ -> [b'0'-b'9']
    #[inline]
    fn reduce__DigitPlusInner6_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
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
        let mut __rustylr_data_0 = Self::__take__terminals::<true>(__data_stack);
        let __rustylr_data_0 = Self::custom_reduce_action_0(
                __rustylr_data_0,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        let mut A = __rustylr_data_0;
        debug_assert!(__push_data);
        let __res = {
            let __step: fn(i64, u8) -> i64 = |acc, d| {
                acc.wrapping_mul(10).wrapping_add(d as i64)
            };
            __step(0i64, A)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Digit+ -> Digit+ [b'0'-b'9']
    #[inline]
    fn reduce__DigitPlusInner6_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<std::ops::Range<usize>, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__terminals::<false>(__data_stack);
        let mut Ap = Self::__take__variant1::<true>(__data_stack);
        let __rustylr_data_1 = Self::custom_reduce_action_0(
                __rustylr_data_1,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        let mut A = __rustylr_data_1;
        debug_assert!(__push_data);
        let __res = {
            let __step: fn(i64, u8) -> i64 = |acc, d| {
                acc.wrapping_mul(10).wrapping_add(d as i64)
            };
            __step(Ap, A)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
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
                Self::Empty => Self::Empty,
                Self::__Allocator(never, _) => match *never {}
            },
        )
    }
    type Term = u8;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = ();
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
        Ok(Self::__terminals(term))
    }
    #[inline(always)]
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
            0usize => {
                Self::reduce_Number_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            1usize => {
                Self::reduce_Expr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_Expr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::reduce_Expr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_Expr_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_Expr_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_Expr_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_Expr_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize => {
                Self::reduce__DigitPlusInner6_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce__DigitPlusInner6_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            11usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            10usize => {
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
}
::rusty_lr::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (u8, "u8", false, & ["%tokentype"]), (i64,
    "i64", false, & ["Digit+", "Expr", "Number"])
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr::parser::table::PackedActions<u8, 12usize, 7usize>,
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
        rule_names: &[0, 1, 1, 1, 1, 1, 1, 1, 2, 2, 3, 3, 4, 4, 5, 6],
        rule_lengths: &[3, 1, 5, 3, 3, 3, 3, 3, 1, 2, 1, 0, 1, 2, 1, 3],
        shift_term_data: &[
            2147516427, 196608, 131075, 819204, 884741, 458758, 2148433930, 196608,
            196608, 262145, 589829, 2148139015, 196608, 327682, 131075, 393220, 524293,
            458758, 196608, 196608, 131075, 458758, 196608, 196608, 131075, 458758,
            196608, 2148204551, 196608, 196608, 131075, 458758, 196608, 131075, 458758,
        ],
        shift_term_offsets: &[
            0, 1, 2, 2, 7, 8, 8, 9, 12, 13, 18, 19, 19, 20, 22, 23, 23, 24, 26, 27, 27,
            27, 28, 28, 29, 29, 30, 32, 33, 35, 35,
        ],
        shift_term_folds: &[
            1, 67108872, 7, 67108872, 8, 50331657, 12, 67108872, 18, 67108872, 19,
            67108872, 22, 67108872, 23, 67108872, 26, 67108872, 28, 67108872, 29,
            67108872, 32, 67108872,
        ],
        shift_nonterm_data: &[
            2147549184, 2147581953, 2147680258, 2147713027, 2147549184, 2147647489,
            2147680258, 2147713027, 2148171780, 2148237317, 2147549184, 2147778561,
            2147680258, 2147713027, 2147680258, 2147844099, 2147549184, 2147909633,
            2147680258, 2147713027, 2147549184, 2147975169, 2147680258, 2147713027,
            2147549184, 2148040705, 2147680258, 2147713027, 2147549184, 2148106241,
            2147680258, 2147713027, 2147680258, 2148270083, 2147549184, 2148335617,
            2147680258, 2147713027, 2147549184, 2148401153, 2147680258, 2147713027,
        ],
        shift_nonterm_offsets: &[
            0, 0, 4, 4, 4, 8, 8, 8, 10, 14, 14, 16, 16, 20, 20, 24, 24, 28, 28, 32, 32,
            32, 32, 32, 34, 34, 38, 38, 42, 42, 42,
        ],
        reduce_data: &[
            1, 1, 11, 5, 1, 11, 7, 1, 11, 2, 1, 1, 3, 1, 1, 4, 1, 1, 5, 1, 1, 6, 1, 1,
            10, 1, 1, 1, 1, 11, 5, 1, 11, 7, 1, 11, 2, 1, 5, 3, 1, 5, 4, 1, 5, 5, 1, 5,
            6, 1, 5, 10, 1, 5, 1, 1, 10, 2, 1, 10, 3, 1, 10, 4, 1, 10, 5, 1, 10, 6, 1,
            10, 7, 1, 10, 10, 1, 10, 1, 1, 11, 5, 1, 11, 7, 1, 11, 2, 1, 11, 3, 1, 11, 4,
            1, 11, 5, 1, 11, 6, 1, 11, 10, 1, 11, 2, 1, 2, 3, 1, 2, 4, 1, 2, 5, 1, 2, 6,
            1, 2, 10, 1, 2, 1, 1, 11, 5, 1, 11, 7, 1, 11, 2, 1, 3, 4, 1, 3, 5, 1, 3, 1,
            1, 11, 5, 1, 11, 7, 1, 11, 2, 1, 6, 3, 1, 6, 4, 1, 6, 5, 1, 6, 6, 1, 6, 10,
            1, 6, 1, 1, 11, 5, 1, 11, 7, 1, 11, 2, 1, 4, 4, 1, 4, 5, 1, 4, 1, 1, 11, 5,
            1, 11, 7, 1, 11, 2, 1, 7, 3, 1, 7, 4, 1, 7, 5, 1, 7, 6, 1, 7, 10, 1, 7, 0, 1,
            12, 2, 1, 12, 3, 1, 12, 4, 1, 12, 5, 1, 12, 6, 1, 12, 7, 1, 12, 10, 1, 12, 0,
            1, 14, 2, 1, 14, 3, 1, 14, 4, 1, 14, 5, 1, 14, 6, 1, 14, 10, 1, 14, 0, 1, 13,
            2, 1, 13, 3, 1, 13, 4, 1, 13, 5, 1, 13, 6, 1, 13, 7, 1, 13, 10, 1, 13, 2, 1,
            11, 3, 1, 11, 4, 1, 11, 5, 1, 11, 6, 1, 11, 10, 1, 11, 2, 1, 0, 3, 1, 0, 4,
            1, 0, 5, 1, 0, 6, 1, 0, 10, 1, 0, 1, 1, 11, 5, 1, 11, 7, 1, 11, 4, 1, 3, 5,
            1, 3, 10, 1, 3, 1, 1, 11, 5, 1, 11, 7, 1, 11, 4, 1, 4, 5, 1, 4, 10, 1, 4,
        ],
        reduce_offsets: &[
            0, 0, 9, 27, 27, 36, 54, 78, 78, 87, 87, 105, 123, 132, 141, 150, 168, 177,
            186, 195, 213, 237, 258, 282, 300, 318, 327, 336, 345, 354, 354,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = u8;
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
        static MASKS: [u64; 30usize] = [
            0u64, 0u64, 1148u64, 0u64, 0u64, 1148u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            1148u64, 0u64, 0u64, 0u64, 1148u64, 0u64, 0u64, 0u64, 1148u64, 1277u64, 0u64,
            1277u64, 0u64, 1148u64, 0u64, 0u64, 0u64, 0u64, 0u64,
        ];
        static RULES: [u16; 30usize] = [
            0u16, 0u16, 2u16, 0u16, 0u16, 6u16, 0u16, 0u16, 0u16, 0u16, 0u16, 3u16, 0u16,
            0u16, 0u16, 7u16, 0u16, 0u16, 0u16, 8u16, 13u16, 0u16, 14u16, 0u16, 1u16,
            0u16, 0u16, 0u16, 0u16, 0u16,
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
        static ACTIONS: [u32; 360usize] = Parser::__ROWS.actions::<360usize>(12usize);
        static GOTOS: [u16; 210usize] = Parser::__ROWS.gotos::<210usize>(7usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 12usize,
            goto_width: 7usize,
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
            }; 16usize];
            let mut i = 0;
            while i < 16usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 30usize];
            states[29usize] = StaticState::Accept;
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
                        let mut ids = [0; 16usize];
                        let mut i = 0;
                        while i < 16usize {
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
        