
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
///Alias of [`ExprDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type ExprContext = ExprDfsContext;
#[allow(non_camel_case_types, dead_code)]
pub type ExprDfsContext = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    Data,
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
pub type Tables = ::rusty_lr::parser::table::DirectDenseTables<
    TerminalClasses,
    NonTerminals,
    u8,
    u8,
    12usize,
    7usize,
>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr::parser::nondeterministic::ParseError<
    u8,
    std::ops::Range<usize>,
    ::rusty_lr::DefaultReduceActionError,
    (),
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
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 12usize, "Terminal class index {} is out of bounds (max {})", value,
            12usize
        );
        unsafe { ::std::mem::transmute(value as usize) }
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
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 7usize, "Non-terminal index {} is out of bounds (max {})", value,
            7usize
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
pub enum __RustyLRData<__RustyLRData0, __RustyLRData1> {
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    Empty,
}
pub type Data = __RustyLRData<u8, i64>;
impl ::std::fmt::Debug for Data {
    fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
        match self {
            Self::__terminals(..) => f.write_str(stringify!(__terminals)),
            Self::__variant1(..) => f.write_str(stringify!(__variant1)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct ExprExtracter;
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data> for ExprExtracter {
    type StartType = i64;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: Data) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            Data::__variant1(val) => Some(val),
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
        mut d: u8,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<u8, ::rusty_lr::DefaultReduceActionError> {
        Ok({ d - b'0' })
    }
    #[inline(always)]
    fn __take__terminals<const KEEP: bool>(stack: &mut ::std::vec::Vec<Self>) -> u8 {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__terminals(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant1<const KEEP: bool>(stack: &mut ::std::vec::Vec<Self>) -> i64 {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant1(value) = slot else { unreachable!() };
        value
    }
    ///Number -> 32u8* Digit+ 32u8*
    #[inline]
    fn reduce_Number_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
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
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ds = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { ds };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Number
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut n = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            n.wrapping_add((__rustylr_location0.end - __rustylr_location0.start) as i64)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> 32u8* b'(' Expr b')' 32u8*
    #[inline]
    fn reduce_Expr_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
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
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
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
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { a.wrapping_add(b) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr b'-' Expr
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { a.wrapping_sub(b) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr b'*' Expr
    #[inline]
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { a.wrapping_mul(b) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr b'/' Expr
    #[inline]
    fn reduce_Expr_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { if b == 0 { a } else { a.wrapping_div(b) } };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> 32u8* b'-' Expr
    #[inline]
    fn reduce_Expr_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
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
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut e = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { e.wrapping_neg() };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Digit+ -> [b'0'-b'9']
    #[inline]
    fn reduce__DigitPlusInner6_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_data_0 = Self::__take__terminals::<true>(__data_stack);
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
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
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<std::ops::Range<usize>>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<u8>,
        data: &mut (),
        __rustylr_location0: &mut std::ops::Range<usize>,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__terminals::<false>(__data_stack);
        let mut Ap = Self::__take__variant1::<true>(__data_stack);
        let __rustylr_data_1 = Self::custom_reduce_action_0(
            __rustylr_data_1,
            data,
            __rustylr_location0,
        )?;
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
impl ::rusty_lr::parser::semantic_value::SemanticValue for Data {
    type Term = u8;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = ();
    #[inline]
    fn repeat_eof(
        values: &mut Vec<Self>,
        locations: &mut Vec<Self::Location>,
        push: bool,
        rule: usize,
        data: &mut Self::UserData,
        count: usize,
    ) -> Option<Result<(), (usize, Self::ReduceActionError)>> {
        match rule {
            3usize => {
                for completed in 0..count {
                    let mut location = <Self::Location as ::rusty_lr::Location>::new(
                        ::std::iter::empty(),
                        0,
                    );
                    if let Err(source) = Self::reduce_Expr_2(
                        values,
                        locations,
                        push,
                        &::rusty_lr::TerminalSymbol::Eof,
                        data,
                        &mut location,
                    ) {
                        return Some(Err((completed, source)));
                    }
                }
                Some(Ok(()))
            }
            4usize => {
                for completed in 0..count {
                    let mut location = <Self::Location as ::rusty_lr::Location>::new(
                        ::std::iter::empty(),
                        0,
                    );
                    if let Err(source) = Self::reduce_Expr_3(
                        values,
                        locations,
                        push,
                        &::rusty_lr::TerminalSymbol::Eof,
                        data,
                        &mut location,
                    ) {
                        return Some(Err((completed, source)));
                    }
                }
                Some(Ok(()))
            }
            5usize => {
                for completed in 0..count {
                    let mut location = <Self::Location as ::rusty_lr::Location>::new(
                        ::std::iter::empty(),
                        0,
                    );
                    if let Err(source) = Self::reduce_Expr_4(
                        values,
                        locations,
                        push,
                        &::rusty_lr::TerminalSymbol::Eof,
                        data,
                        &mut location,
                    ) {
                        return Some(Err((completed, source)));
                    }
                }
                Some(Ok(()))
            }
            6usize => {
                for completed in 0..count {
                    let mut location = <Self::Location as ::rusty_lr::Location>::new(
                        ::std::iter::empty(),
                        0,
                    );
                    if let Err(source) = Self::reduce_Expr_5(
                        values,
                        locations,
                        push,
                        &::rusty_lr::TerminalSymbol::Eof,
                        data,
                        &mut location,
                    ) {
                        return Some(Err((completed, source)));
                    }
                }
                Some(Ok(()))
            }
            7usize => {
                for completed in 0..count {
                    let mut location = <Self::Location as ::rusty_lr::Location>::new(
                        ::std::iter::empty(),
                        0,
                    );
                    if let Err(source) = Self::reduce_Expr_6(
                        values,
                        locations,
                        push,
                        &::rusty_lr::TerminalSymbol::Eof,
                        data,
                        &mut location,
                    ) {
                        return Some(Err((completed, source)));
                    }
                }
                Some(Ok(()))
            }
            _ => None,
        }
    }
    type Location = std::ops::Range<usize>;
    const ELIDE_NOOP_LOCATION_STACK: bool = <std::ops::Range<
        usize,
    > as ::rusty_lr::Location>::IS_NOOP;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(term: Self::Term) -> Self {
        Self::__terminals(term)
    }
    #[inline]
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
                data_stack.push(Self::Empty);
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
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                let rows = &Self::__ROWS;
                const SHIFT_TERM_FOLDS: &[u32] = Parser::__ROWS.shift_term_folds;
                let mut shift_term_fold_cursor = 0usize;
                let num_rules = 16usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(rows.rule_names[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: rows.rule_lengths[i] as usize,
                        });
                }
                let num_states = 30usize;
                let mut state_rows = Vec::with_capacity(num_states);
                for i in 0..num_states {
                    let term_start = rows.shift_term_offsets[i] as usize;
                    let term_end = rows.shift_term_offsets[i + 1] as usize;
                    let mut shift_goto_map_term = Vec::with_capacity(
                        term_end - term_start,
                    );
                    for idx in term_start..term_end {
                        let val = rows.shift_term_data[idx];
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
                            ::rusty_lr::parser::table::FoldAction::from_packed(packed)
                        } else {
                            ::rusty_lr::parser::table::FoldAction::None
                        };
                        shift_goto_map_term
                            .push((
                                term_class,
                                ::rusty_lr::parser::table::IntermediateShift::with_fold(
                                    state,
                                    push,
                                    fold,
                                ),
                            ));
                    }
                    let nonterm_start = rows.shift_nonterm_offsets[i] as usize;
                    let nonterm_end = rows.shift_nonterm_offsets[i + 1] as usize;
                    let mut shift_goto_map_nonterm = Vec::with_capacity(
                        nonterm_end - nonterm_start,
                    );
                    for idx in nonterm_start..nonterm_end {
                        let val = rows.shift_nonterm_data[idx];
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
                    let reduce_start = rows.reduce_offsets[i] as usize;
                    let reduce_end = rows.reduce_offsets[i + 1] as usize;
                    let mut reduce_map = Vec::new();
                    let mut shift_first_terms = Vec::new();
                    let mut idx = reduce_start;
                    while idx < reduce_end {
                        let term_val = rows.reduce_data[idx];
                        let term_class = TerminalClasses::from_usize(
                            (term_val & 0x7fff) as usize,
                        );
                        if (term_val >> 31) != 0 {
                            shift_first_terms.push(term_class);
                        }
                        let len = rows.reduce_data[idx + 1] as usize;
                        let mut rules = Vec::with_capacity(len);
                        for r_idx in 0..len {
                            rules.push(rows.reduce_data[idx + 2 + r_idx] as usize);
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
                debug_assert_eq!(shift_term_fold_cursor, SHIFT_TERM_FOLDS.len());
                ::rusty_lr::parser::table::IntermediateTables {
                    state_rows,
                    rules,
                }
                    .into()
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
        