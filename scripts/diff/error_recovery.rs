
// ================================User Codes Begin================================
use crate::tokens::ErrToken;

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 13
# of states: 30

0: Program -> Stmt+
1: Stmt -> kw_let ident eq Expr semi
2: Stmt -> kw_return Expr semi
3: Stmt -> lbrace Stmt* rbrace
4: Stmt -> error semi
5: Expr -> Expr plus Expr
6: Expr -> Expr star Expr
7: Expr -> lparen Expr rparen
8: Expr -> ident
9: Expr -> num
10: Stmt+ -> Stmt
11: Stmt+ -> Stmt+ Stmt
12: Stmt+ -> Stmt+
13: Stmt* -> Stmt+
14: Stmt* ->
15: Augmented -> VirtualStart(0) Program eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
/**Parse `Program` from an iterator of `ErrToken` tokens.

`ProgramContext::new(()).parse(input)` returns the first successful `(value, userdata)` pair or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `u64`
- **User data** `()`
- **Location** `::rusty_lr::DefaultLocation`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. If the user data implements `Default`, `default()` also works. `new_in((), allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
#[allow(non_camel_case_types, dead_code)]
pub type ProgramContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ProgramDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
///Depth-first context for [`ProgramContext`]. The allocator can be a borrowed handle.
pub type ProgramDfsContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    __Data<__RustyLRAllocator>,
    ProgramExtracter,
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

At a failing position, `term()` identifies the `ErrToken` token or EOF. `location()` borrows the location of type `::rusty_lr::DefaultLocation`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr::DefaultReduceActionError`. Each entry in `branch_errors` owns user data of type `()`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    ErrToken,
    ::rusty_lr::DefaultLocation,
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
    kw_let,
    TermClass1,
    kw_return,
    ident,
    num,
    eq,
    lparen,
    rparen,
    lbrace,
    rbrace,
    semi,
    plus,
    star,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 16usize, "Terminal class index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::rusty_lr::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = ErrToken;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::kw_let => "kw_let",
            TerminalClasses::TermClass1 => "[bad, <Others>]",
            TerminalClasses::kw_return => "kw_return",
            TerminalClasses::ident => "ident",
            TerminalClasses::num => "num",
            TerminalClasses::eq => "eq",
            TerminalClasses::lparen => "lparen",
            TerminalClasses::rparen => "rparen",
            TerminalClasses::lbrace => "lbrace",
            TerminalClasses::rbrace => "rbrace",
            TerminalClasses::semi => "semi",
            TerminalClasses::plus => "plus",
            TerminalClasses::star => "star",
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
            ErrToken::Let => TerminalClasses::kw_let,
            ErrToken::Return => TerminalClasses::kw_return,
            ErrToken::Ident(_) => TerminalClasses::ident,
            ErrToken::Num(_) => TerminalClasses::num,
            ErrToken::Eq => TerminalClasses::eq,
            ErrToken::Plus => TerminalClasses::plus,
            ErrToken::Star => TerminalClasses::star,
            ErrToken::LParen => TerminalClasses::lparen,
            ErrToken::RParen => TerminalClasses::rparen,
            ErrToken::LBrace => TerminalClasses::lbrace,
            ErrToken::RBrace => TerminalClasses::rbrace,
            ErrToken::Semi => TerminalClasses::semi,
            ErrToken::Bad => TerminalClasses::TermClass1,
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
    Program,
    Stmt,
    Expr,
    _StmtPlusInner3,
    _StmtPlus4,
    _StmtStar5,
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
            NonTerminals::Program => "Program",
            NonTerminals::Stmt => "Stmt",
            NonTerminals::Expr => "Expr",
            NonTerminals::_StmtPlusInner3 => "Stmt+",
            NonTerminals::_StmtPlus4 => "Stmt+",
            NonTerminals::_StmtStar5 => "Stmt*",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Program => None,
            NonTerminals::Stmt => None,
            NonTerminals::Expr => None,
            NonTerminals::_StmtPlusInner3 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_StmtPlus4 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_StmtStar5 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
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
> {
    __Allocator(
        ::core::convert::Infallible,
        ::core::marker::PhantomData<__RustyLRAllocator>,
    ),
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    __variant2(__RustyLRData2),
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<
    __RustyLRAllocator,
    ErrToken,
    u64,
    Vec<u64, __RustyLRAllocator>,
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
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct ProgramExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for ProgramExtracter {
    type StartType = u64;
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
    #[inline(always)]
    fn __take__terminals<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> ErrToken {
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
    ) -> u64 {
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
    ) -> Vec<u64, __RustyLRAllocator> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant2(value) = slot else { unreachable!() };
        value
    }
    ///Program -> Stmt+
    #[inline]
    fn reduce_Program_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut stmts = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                stmts
                    .into_iter()
                    .fold(0u64, |acc, v| acc.wrapping_mul(31).wrapping_add(v))
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> kw_let ident eq Expr semi
    #[inline]
    fn reduce_Stmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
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
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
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
        __data_stack.truncate(__data_stack.len() - 1);
        let mut val = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let ErrToken::Ident(id) = name else { unreachable!() };
                (id as u64).wrapping_mul(11).wrapping_add(val)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> kw_return Expr semi
    #[inline]
    fn reduce_Stmt_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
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
        let mut val = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ val.wrapping_add(23) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> lbrace Stmt* rbrace
    #[inline]
    fn reduce_Stmt_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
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
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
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
        let mut stmts = Self::__take__variant2::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                stmts
                    .into_iter()
                    .fold(7u64, |acc, v| acc.wrapping_mul(13).wrapping_add(v))
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> error semi
    #[inline]
    fn reduce_Stmt_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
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
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 999 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr plus Expr
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
    ///Expr -> Expr star Expr
    #[inline]
    fn reduce_Expr_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
    ///Expr -> lparen Expr rparen
    #[inline]
    fn reduce_Expr_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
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
        let mut e = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = e;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> ident
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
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
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let ErrToken::Ident(id) = name else { unreachable!() };
                id as u64
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> num
    #[inline]
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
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
        let mut n = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let ErrToken::Num(v) = n else { unreachable!() };
                v
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt+ -> Stmt
    #[inline]
    fn reduce__StmtPlusInner3_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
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
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            ::rusty_lr::parser::allocation::start_list(__first, __rustylr_allocator)?
        };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///Stmt+ -> Stmt+ Stmt
    #[inline]
    fn reduce__StmtPlusInner3_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant1::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push_value(A)?,
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Stmt* ->
    #[inline]
    fn reduce__StmtStar5_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<ErrToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = ::rusty_lr::__prelude::Vec::new_in(__rustylr_allocator);
        __data_stack.push_value(Self::__variant2(__res))?;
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
    type Term = ErrToken;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = ();
    ::rusty_lr::__rusty_lr_spare_stack!(
        Data, < Parser as ::rusty_lr::parser::Parser > ::StateIndex
    );
    const COMPILED_BATCH: bool = true;
    #[inline(always)]
    #[allow(unreachable_code, unused_assignments)]
    fn compiled_batch<
        I: ::rusty_lr::parser::table::Index,
        T: Iterator<Item = (Self::Term, Self::Location, usize)>,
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
        'tokens: while let Some((term, l, class)) = current {
            loop {
                state = match state {
                    1usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            2usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(15usize))?;
                                state = 15usize;
                                break;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(18usize))?;
                                state = 18usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    2usize => {
                        match (*offset as usize, class) {
                            (0, 3usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    values
                                        .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                    states.push_value(I::from_usize_unchecked(2usize))?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 5usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(3usize))?;
                                    *offset = 0u16;
                                }
                                state = 3usize;
                                break;
                            }
                            (1usize, 5usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(3usize))?;
                                state = 3usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    3usize => {
                        match class {
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            4usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(5usize))?;
                                state = 5usize;
                                break;
                            }
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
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
                            7usize | 10usize | 11usize | 12usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                if class == 7usize
                                    && !(match base {
                                        6usize => true,
                                        9usize | 11usize => {
                                            match states[depth - 3usize].into_usize() {
                                                6usize => true,
                                                9usize | 11usize => {
                                                    match states[depth - 5usize].into_usize() {
                                                        6usize => true,
                                                        _ => false,
                                                    }
                                                }
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                if class == 10usize
                                    && !(match base {
                                        3usize | 15usize => true,
                                        9usize | 11usize => {
                                            match states[depth - 3usize].into_usize() {
                                                3usize | 15usize => true,
                                                9usize | 11usize => {
                                                    match states[depth - 5usize].into_usize() {
                                                        3usize | 15usize => true,
                                                        _ => false,
                                                    }
                                                }
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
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
                                    8usize,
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
                    5usize => {
                        match class {
                            7usize | 10usize | 11usize | 12usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                if class == 7usize
                                    && !(match base {
                                        6usize => true,
                                        9usize | 11usize => {
                                            match states[depth - 3usize].into_usize() {
                                                6usize => true,
                                                9usize | 11usize => {
                                                    match states[depth - 5usize].into_usize() {
                                                        6usize => true,
                                                        _ => false,
                                                    }
                                                }
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                if class == 10usize
                                    && !(match base {
                                        3usize | 15usize => true,
                                        9usize | 11usize => {
                                            match states[depth - 3usize].into_usize() {
                                                3usize | 15usize => true,
                                                9usize | 11usize => {
                                                    match states[depth - 5usize].into_usize() {
                                                        3usize | 15usize => true,
                                                        _ => false,
                                                    }
                                                }
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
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
                                    9usize,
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
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            4usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(5usize))?;
                                state = 5usize;
                                break;
                            }
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                {
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(6usize))?;
                                }
                                loop {
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 6usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        values.push_value(Self::new_empty())?;
                                        states.push_value(I::from_usize_unchecked(6usize))?;
                                    }
                                }
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    7usize => {
                        match class {
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(8usize))?;
                                state = 8usize;
                                break;
                            }
                            11usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(9usize))?;
                                state = 9usize;
                                break;
                            }
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(11usize))?;
                                state = 11usize;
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
                            7usize | 10usize | 11usize | 12usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                if class == 7usize
                                    && !(match base {
                                        6usize => true,
                                        9usize | 11usize => {
                                            match states[depth - 3usize].into_usize() {
                                                6usize => true,
                                                9usize | 11usize => {
                                                    match states[depth - 5usize].into_usize() {
                                                        6usize => true,
                                                        _ => false,
                                                    }
                                                }
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                if class == 10usize
                                    && !(match base {
                                        3usize | 15usize => true,
                                        9usize | 11usize => {
                                            match states[depth - 3usize].into_usize() {
                                                3usize | 15usize => true,
                                                9usize | 11usize => {
                                                    match states[depth - 5usize].into_usize() {
                                                        3usize | 15usize => true,
                                                        _ => false,
                                                    }
                                                }
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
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
                    9usize => {
                        match class {
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            4usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(5usize))?;
                                state = 5usize;
                                break;
                            }
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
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
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(11usize))?;
                                state = 11usize;
                                break;
                            }
                            7usize | 10usize | 11usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                if class == 7usize
                                    && !(match base {
                                        6usize => true,
                                        9usize | 11usize => {
                                            match states[depth - 3usize].into_usize() {
                                                6usize => true,
                                                9usize | 11usize => {
                                                    match states[depth - 5usize].into_usize() {
                                                        6usize => true,
                                                        _ => false,
                                                    }
                                                }
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                if class == 10usize
                                    && !(match base {
                                        3usize | 15usize => true,
                                        9usize | 11usize => {
                                            match states[depth - 3usize].into_usize() {
                                                3usize | 15usize => true,
                                                9usize | 11usize => {
                                                    match states[depth - 5usize].into_usize() {
                                                        3usize | 15usize => true,
                                                        _ => false,
                                                    }
                                                }
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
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
                    11usize => {
                        match class {
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            4usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(5usize))?;
                                state = 5usize;
                                break;
                            }
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    12usize => {
                        match class {
                            7usize | 10usize | 11usize | 12usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                if class == 7usize
                                    && !(match base {
                                        6usize => true,
                                        9usize | 11usize => {
                                            match states[depth - 3usize].into_usize() {
                                                6usize => true,
                                                9usize | 11usize => {
                                                    match states[depth - 5usize].into_usize() {
                                                        6usize => true,
                                                        _ => false,
                                                    }
                                                }
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                if class == 10usize
                                    && !(match base {
                                        3usize | 15usize => true,
                                        9usize | 11usize => {
                                            match states[depth - 3usize].into_usize() {
                                                3usize | 15usize => true,
                                                9usize | 11usize => {
                                                    match states[depth - 5usize].into_usize() {
                                                        3usize | 15usize => true,
                                                        _ => false,
                                                    }
                                                }
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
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
                    13usize => {
                        match class {
                            11usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(9usize))?;
                                state = 9usize;
                                break;
                            }
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(11usize))?;
                                state = 11usize;
                                break;
                            }
                            10usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(14usize))?;
                                state = 14usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    14usize => {
                        match class {
                            0usize | 2usize | 8usize | 9usize => {
                                let depth = states.len() - 5usize;
                                let base = states[depth - 1].into_usize();
                                if class == 9usize
                                    && !(match base {
                                        1usize | 18usize => {
                                            match base {
                                                18usize => true,
                                                _ => false,
                                            }
                                        }
                                        22usize | 28usize => {
                                            match states[depth - 2usize].into_usize() {
                                                18usize => true,
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                let cell = tables.gotos[base * tables.goto_width + 1usize]
                                    as usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    1usize,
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
                    15usize => {
                        match class {
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(4usize))?;
                                state = 4usize;
                                break;
                            }
                            4usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(5usize))?;
                                state = 5usize;
                                break;
                            }
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                state = 6usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    16usize => {
                        match class {
                            11usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(9usize))?;
                                state = 9usize;
                                break;
                            }
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(11usize))?;
                                state = 11usize;
                                break;
                            }
                            10usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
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
                    17usize => {
                        match class {
                            0usize | 2usize | 8usize | 9usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                if class == 9usize
                                    && !(match base {
                                        1usize | 18usize => {
                                            match base {
                                                18usize => true,
                                                _ => false,
                                            }
                                        }
                                        22usize | 28usize => {
                                            match states[depth - 2usize].into_usize() {
                                                18usize => true,
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                let cell = tables.gotos[base * tables.goto_width + 1usize]
                                    as usize;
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
                    18usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            2usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(15usize))?;
                                state = 15usize;
                                break;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                {
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(18usize))?;
                                }
                                loop {
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 8usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        values.push_value(Self::new_empty())?;
                                        states.push_value(I::from_usize_unchecked(18usize))?;
                                    }
                                }
                            }
                            9usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32792usize;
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
                                states.push_value(I::from_usize_unchecked(dest))?;
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(25usize))?;
                                state = 25usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    19usize => {
                        match class {
                            10usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(20usize))?;
                                state = 20usize;
                                break;
                            }
                            _ => {
                                if states.len() >= 2
                                    && matches!(
                                        states[states.len() - 2].into_usize(), 1usize | 18usize |
                                        22usize | 28usize
                                    )
                                {
                                    *values.last_mut().unwrap() = Self::new_empty();
                                    break;
                                }
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    20usize => {
                        match class {
                            0usize | 2usize | 8usize | 9usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                if class == 9usize
                                    && !(match base {
                                        1usize | 18usize => {
                                            match base {
                                                18usize => true,
                                                _ => false,
                                            }
                                        }
                                        22usize | 28usize => {
                                            match states[depth - 2usize].into_usize() {
                                                18usize => true,
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                let cell = tables.gotos[base * tables.goto_width + 1usize]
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
                    21usize => {
                        match class {
                            0usize | 2usize | 8usize | 9usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                if class == 9usize
                                    && !(match base {
                                        18usize => true,
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                let cell = (if base == 18usize {
                                    32790usize
                                } else {
                                    32796usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    10usize,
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
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            2usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(15usize))?;
                                state = 15usize;
                                break;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(18usize))?;
                                state = 18usize;
                                break;
                            }
                            9usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32792usize;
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
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(25usize))?;
                                state = 25usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    23usize => {
                        match class {
                            0usize | 2usize | 8usize | 9usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                if class == 9usize
                                    && !(match base {
                                        18usize => true,
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                let cell = (if base == 18usize {
                                    32790usize
                                } else {
                                    32796usize
                                });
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
                    24usize => {
                        match class {
                            9usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(25usize))?;
                                state = 25usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    25usize => {
                        match class {
                            0usize | 2usize | 8usize | 9usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                if class == 9usize
                                    && !(match base {
                                        1usize | 18usize => {
                                            match base {
                                                18usize => true,
                                                _ => false,
                                            }
                                        }
                                        22usize | 28usize => {
                                            match states[depth - 2usize].into_usize() {
                                                18usize => true,
                                                _ => false,
                                            }
                                        }
                                        _ => false,
                                    })
                                {
                                    *look = Some((term, l, class));
                                    return Ok(());
                                }
                                let cell = tables.gotos[base * tables.goto_width + 1usize]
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
                    28usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            2usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(15usize))?;
                                state = 15usize;
                                break;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                states.push_value(I::from_usize_unchecked(18usize))?;
                                state = 18usize;
                                break;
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
                Self::reduce_Program_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            1usize => {
                Self::reduce_Stmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_Stmt_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::reduce_Stmt_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_Stmt_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_Expr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_Expr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_Expr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            8usize => {
                Self::reduce_Expr_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            9usize => {
                Self::reduce_Expr_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            10usize => {
                Self::reduce__StmtPlusInner3_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce__StmtPlusInner3_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce__StmtStar5_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize | 13usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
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
            10usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777226u32),
            11usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554443u32),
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
            10usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    ::rusty_lr::parser::allocation::start_list(
                        __first,
                        __rustylr_allocator,
                    )?
                };
                *slot = Self::__variant2(__res);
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
            11usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
        Ok(())
    }
}
::rusty_lr::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (ErrToken, "ErrToken", false, &
    ["%tokentype"]), (u64, "u64", false, & ["Expr", "Program", "Stmt"]), (Vec < u64,
    __RustyLRAllocator >, "Vec<u64, $allocator>", false, & ["Stmt*", "Stmt+"])
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr::parser::table::FlatActions<u8, u8, 16usize, 7usize, false>,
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
        rule_names: &[0, 1, 1, 1, 1, 2, 2, 2, 2, 2, 3, 3, 4, 5, 5, 6],
        rule_lengths: &[1, 5, 3, 3, 2, 3, 3, 3, 1, 1, 1, 2, 1, 1, 0, 3],
        shift_term_data: &[
            2147516431, 65536, 491522, 589832, 2148106253, 2147614723, 2147647492,
            196614, 2147614723, 2147647492, 196614, 262151, 294923, 360460, 2147614723,
            2147647492, 196614, 360460, 2147614723, 2147647492, 196614, 458762, 294923,
            360460, 2147614723, 2147647492, 196614, 557066, 294923, 360460, 65536,
            491522, 589832, 2148106253, 655370, 65536, 491522, 589832, 2148106253,
            819209, 2148368398, 65536, 491522, 589832, 2148106253,
        ],
        shift_term_offsets: &[
            0, 1, 5, 5, 8, 8, 8, 11, 14, 14, 17, 18, 21, 21, 24, 24, 27, 30, 30, 34, 35,
            35, 35, 39, 39, 40, 40, 41, 41, 45, 45,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2148335616, 2148171777, 2148401155, 2148433924, 2147909634, 2147713026,
            2147811330, 2147876866, 2148007938, 2148171777, 2148204547, 2148270085,
            2148237313, 2148237313,
        ],
        shift_nonterm_offsets: &[
            0, 0, 4, 4, 5, 5, 5, 6, 6, 6, 7, 7, 8, 8, 8, 8, 9, 9, 9, 12, 12, 12, 12, 13,
            13, 13, 13, 13, 13, 14, 14,
        ],
        reduce_data: &[
            7, 1, 8, 10, 1, 8, 11, 1, 8, 12, 1, 8, 7, 1, 9, 10, 1, 9, 11, 1, 9, 12, 1, 9,
            7, 1, 7, 10, 1, 7, 11, 1, 7, 12, 1, 7, 7, 1, 5, 10, 1, 5, 11, 1, 5, 7, 1, 6,
            10, 1, 6, 11, 1, 6, 12, 1, 6, 0, 1, 1, 2, 1, 1, 8, 1, 1, 9, 1, 1, 13, 1, 1,
            14, 1, 1, 0, 1, 2, 2, 1, 2, 8, 1, 2, 9, 1, 2, 13, 1, 2, 14, 1, 2, 9, 1, 14,
            0, 1, 4, 2, 1, 4, 8, 1, 4, 9, 1, 4, 13, 1, 4, 14, 1, 4, 0, 1, 10, 2, 1, 10,
            8, 1, 10, 9, 1, 10, 13, 1, 10, 14, 1, 10, 9, 1, 13, 0, 1, 11, 2, 1, 11, 8, 1,
            11, 9, 1, 11, 13, 1, 11, 14, 1, 11, 0, 1, 3, 2, 1, 3, 8, 1, 3, 9, 1, 3, 13,
            1, 3, 14, 1, 3, 14, 1, 12, 14, 1, 0,
        ],
        reduce_offsets: &[
            0, 0, 0, 0, 0, 12, 24, 24, 24, 36, 36, 45, 45, 57, 57, 75, 75, 75, 93, 96,
            96, 114, 132, 135, 153, 153, 171, 171, 171, 174, 177,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = ErrToken;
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
        static ACTIONS: [u32; 480usize] = Parser::__ROWS.actions::<480usize>(16usize);
        static GOTOS: [u16; 210usize] = Parser::__ROWS.gotos::<210usize>(7usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 16usize,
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
            states[27usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[2, 3, 2];
            const STEPS: &[u16] = &[32771, 5];
            let mut steps = [ChainStep {
                expected: TerminalClasses::from_usize(0),
                target: ShiftTarget::new(0, false),
                next_offset: 0,
            }; 2usize];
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
                                let mut values = [const { None }; 480usize];
                                values[15] = Some(
                                    TermAction::Shift(ShiftTarget::new(1, true)),
                                );
                                values[16] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[18] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[24] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[29] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, true)),
                                );
                                values[51] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[52] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[54] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[71] = Some(TermAction::Reduce(8));
                                values[74] = Some(TermAction::Reduce(8));
                                values[75] = Some(TermAction::Reduce(8));
                                values[76] = Some(TermAction::Reduce(8));
                                values[87] = Some(TermAction::Reduce(9));
                                values[90] = Some(TermAction::Reduce(9));
                                values[91] = Some(TermAction::Reduce(9));
                                values[92] = Some(TermAction::Reduce(9));
                                values[99] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[100] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[102] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[119] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[123] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[124] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[135] = Some(TermAction::Reduce(7));
                                values[138] = Some(TermAction::Reduce(7));
                                values[139] = Some(TermAction::Reduce(7));
                                values[140] = Some(TermAction::Reduce(7));
                                values[147] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[148] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[150] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[167] = Some(TermAction::Reduce(5));
                                values[170] = Some(TermAction::Reduce(5));
                                values[171] = Some(TermAction::Reduce(5));
                                values[172] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[179] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[180] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[182] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[199] = Some(TermAction::Reduce(6));
                                values[202] = Some(TermAction::Reduce(6));
                                values[203] = Some(TermAction::Reduce(6));
                                values[204] = Some(TermAction::Reduce(6));
                                values[218] = Some(
                                    TermAction::Shift(ShiftTarget::new(14, false)),
                                );
                                values[219] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[220] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[224] = Some(TermAction::Reduce(1));
                                values[226] = Some(TermAction::Reduce(1));
                                values[232] = Some(TermAction::Reduce(1));
                                values[233] = Some(TermAction::Reduce(1));
                                values[237] = Some(TermAction::Reduce(1));
                                values[238] = Some(TermAction::Reduce(1));
                                values[243] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[244] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[246] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[266] = Some(
                                    TermAction::Shift(ShiftTarget::new(17, false)),
                                );
                                values[267] = Some(
                                    TermAction::Shift(ShiftTarget::new(9, false)),
                                );
                                values[268] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, false)),
                                );
                                values[272] = Some(TermAction::Reduce(2));
                                values[274] = Some(TermAction::Reduce(2));
                                values[280] = Some(TermAction::Reduce(2));
                                values[281] = Some(TermAction::Reduce(2));
                                values[285] = Some(TermAction::Reduce(2));
                                values[286] = Some(TermAction::Reduce(2));
                                values[288] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[290] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[296] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[297] = Some(TermAction::Reduce(14));
                                values[301] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, true)),
                                );
                                values[314] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[320] = Some(TermAction::Reduce(4));
                                values[322] = Some(TermAction::Reduce(4));
                                values[328] = Some(TermAction::Reduce(4));
                                values[329] = Some(TermAction::Reduce(4));
                                values[333] = Some(TermAction::Reduce(4));
                                values[334] = Some(TermAction::Reduce(4));
                                values[336] = Some(TermAction::Reduce(10));
                                values[338] = Some(TermAction::Reduce(10));
                                values[344] = Some(TermAction::Reduce(10));
                                values[345] = Some(TermAction::Reduce(10));
                                values[349] = Some(TermAction::Reduce(10));
                                values[350] = Some(TermAction::Reduce(10));
                                values[352] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[354] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[360] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[361] = Some(TermAction::Reduce(13));
                                values[365] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, true)),
                                );
                                values[368] = Some(TermAction::Reduce(11));
                                values[370] = Some(TermAction::Reduce(11));
                                values[376] = Some(TermAction::Reduce(11));
                                values[377] = Some(TermAction::Reduce(11));
                                values[381] = Some(TermAction::Reduce(11));
                                values[382] = Some(TermAction::Reduce(11));
                                values[393] = Some(
                                    TermAction::Shift(ShiftTarget::new(25, false)),
                                );
                                values[400] = Some(TermAction::Reduce(3));
                                values[402] = Some(TermAction::Reduce(3));
                                values[408] = Some(TermAction::Reduce(3));
                                values[409] = Some(TermAction::Reduce(3));
                                values[413] = Some(TermAction::Reduce(3));
                                values[414] = Some(TermAction::Reduce(3));
                                values[430] = Some(
                                    TermAction::Shift(ShiftTarget::new(27, true)),
                                );
                                values[448] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[450] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[456] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[461] = Some(
                                    TermAction::Shift(ShiftTarget::new(19, true)),
                                );
                                values[462] = Some(TermAction::Reduce(12));
                                values[478] = Some(TermAction::Reduce(0));
                                values
                            },
                            spans: &[],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 210usize];
                                values[7] = Some(ShiftTarget::new(26, true));
                                values[8] = Some(ShiftTarget::new(21, true));
                                values[10] = Some(ShiftTarget::new(28, true));
                                values[11] = Some(ShiftTarget::new(29, true));
                                values[23] = Some(ShiftTarget::new(13, true));
                                values[44] = Some(ShiftTarget::new(7, true));
                                values[65] = Some(ShiftTarget::new(10, true));
                                values[79] = Some(ShiftTarget::new(12, true));
                                values[107] = Some(ShiftTarget::new(16, true));
                                values[127] = Some(ShiftTarget::new(21, true));
                                values[129] = Some(ShiftTarget::new(22, true));
                                values[131] = Some(ShiftTarget::new(24, true));
                                values[155] = Some(ShiftTarget::new(23, true));
                                values[197] = Some(ShiftTarget::new(23, true));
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
        