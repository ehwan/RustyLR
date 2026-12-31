
// ================================User Codes Begin================================
use crate::tokens::{CAmbigToken, CAmbigUserData};

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 9
# of states: 35

0: Program -> Stmt+
1: Stmt -> kw_typedef ident semi
2: Stmt -> TypeName star ident semi
3: Stmt -> Expr semi
4: TypeName -> ident
5: Expr -> Expr plus Expr
6: Expr -> Expr star Expr
7: Expr -> lparen TypeName rparen Expr
8: Expr -> lparen Expr rparen
9: Expr -> ident
10: Expr -> int_lit
11: Stmt+ -> Stmt
12: Stmt+ -> Stmt+ Stmt
13: Stmt+ -> Stmt+
14: Augmented -> VirtualStart(0) Program eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
/**Parse `Program` from an iterator of `CAmbigToken` tokens.

`ProgramContext::new(data).parse(input)` returns the first successful `(value, userdata)` pair or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `u64`
- **User data** `CAmbigUserData`
- **Location** `::rusty_lr::DefaultLocation`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. If the user data implements `Default`, `default()` also works. `new_in(data, allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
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
    2usize,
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

At a failing position, `term()` identifies the `CAmbigToken` token or EOF. `location()` borrows the location of type `::rusty_lr::DefaultLocation`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `u8`. Each entry in `branch_errors` owns user data of type `CAmbigUserData`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    CAmbigToken,
    ::rusty_lr::DefaultLocation,
    u8,
    CAmbigUserData,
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
    kw_typedef,
    ident,
    int_lit,
    star,
    plus,
    lparen,
    rparen,
    semi,
    __rustylr_other_terminals,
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
    type Term = CAmbigToken;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::kw_typedef => "kw_typedef",
            TerminalClasses::ident => "ident",
            TerminalClasses::int_lit => "int_lit",
            TerminalClasses::star => "star",
            TerminalClasses::plus => "plus",
            TerminalClasses::lparen => "lparen",
            TerminalClasses::rparen => "rparen",
            TerminalClasses::semi => "semi",
            TerminalClasses::__rustylr_other_terminals => "<Others>",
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
            CAmbigToken::Typedef => TerminalClasses::kw_typedef,
            CAmbigToken::Ident(_) => TerminalClasses::ident,
            CAmbigToken::Int(_) => TerminalClasses::int_lit,
            CAmbigToken::Star => TerminalClasses::star,
            CAmbigToken::Plus => TerminalClasses::plus,
            CAmbigToken::LParen => TerminalClasses::lparen,
            CAmbigToken::RParen => TerminalClasses::rparen,
            CAmbigToken::Semi => TerminalClasses::semi,
            _ => TerminalClasses::__rustylr_other_terminals,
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
    TypeName,
    Expr,
    _StmtPlusInner4,
    _StmtPlus5,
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
            NonTerminals::TypeName => "TypeName",
            NonTerminals::Expr => "Expr",
            NonTerminals::_StmtPlusInner4 => "Stmt+",
            NonTerminals::_StmtPlus5 => "Stmt+",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Program => None,
            NonTerminals::Stmt => None,
            NonTerminals::TypeName => None,
            NonTerminals::Expr => None,
            NonTerminals::_StmtPlusInner4 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_StmtPlus5 => {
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
    CAmbigToken,
    u64,
    String,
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
    ) -> CAmbigToken {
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
    ) -> String {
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
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
        let mut stmts = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, u8> { Ok({ stmts }) })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> kw_typedef ident semi
    #[inline]
    fn reduce_Stmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, u8> {
            Ok({
                let CAmbigToken::Ident(name) = name else { unreachable!() };
                let h = name.len() as u64;
                data.typedefs.push(name);
                h.wrapping_add(1001)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> TypeName star ident semi
    #[inline]
    fn reduce_Stmt_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut var = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ty = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, u8> {
            Ok({
                let CAmbigToken::Ident(var) = var else { unreachable!() };
                (ty.len() as u64)
                    .wrapping_mul(17)
                    .wrapping_add(var.len() as u64)
                    .wrapping_add(2002)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> Expr semi
    #[inline]
    fn reduce_Stmt_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut e = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, u8> { Ok({ e.wrapping_add(3003) }) })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TypeName -> ident
    #[inline]
    fn reduce_TypeName_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
        let __res = (|| -> Result<_, u8> {
            Ok({
                let CAmbigToken::Ident(name) = name else { unreachable!() };
                if data.strict_types && !data.is_typedef(&name) {
                    return Err(1);
                }
                name
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///Expr -> Expr plus Expr
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
        let __res = (|| -> Result<_, u8> { Ok({ a.wrapping_add(b).wrapping_add(1) }) })()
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
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
        let __res = (|| -> Result<_, u8> { Ok({ a.wrapping_mul(b).wrapping_add(3) }) })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> lparen TypeName rparen Expr
    #[inline]
    fn reduce_Expr_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut e = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut ty = Self::__take__variant2::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, u8> {
            Ok({ (ty.len() as u64).wrapping_mul(13).wrapping_add(e) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> lparen Expr rparen
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
        let __res = (|| -> Result<_, u8> {
            Ok({
                let CAmbigToken::Ident(name) = name else { unreachable!() };
                if data.strict_types && data.is_typedef(&name) {
                    return Err(1);
                }
                name.bytes()
                    .fold(0u64, |acc, b| acc.wrapping_mul(7).wrapping_add(b as u64))
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> int_lit
    #[inline]
    fn reduce_Expr_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
        let __res = (|| -> Result<_, u8> {
            Ok({
                let CAmbigToken::Int(v) = n else { unreachable!() };
                v as u64
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt+ -> Stmt
    #[inline]
    fn reduce__StmtPlusInner4_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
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
            let __step: fn(u64, u64) -> u64 = |acc, v| {
                acc.wrapping_mul(31).wrapping_add(v)
            };
            __step(0u64, A)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt+ -> Stmt+ Stmt
    #[inline]
    fn reduce__StmtPlusInner4_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<CAmbigToken>,
        data: &mut CAmbigUserData,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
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
        let mut A = Self::__take__variant1::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| {
                        acc.wrapping_mul(31).wrapping_add(v)
                    };
                    __step(*__rustylr_items, A)
                };
            }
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
                Self::Empty => Self::Empty,
                Self::__Allocator(never, _) => match *never {}
            },
        )
    }
    type Term = CAmbigToken;
    type NonTerm = NonTerminals;
    type ReduceActionError = u8;
    type UserData = CAmbigUserData;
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
    #[inline]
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
                Self::reduce_TypeName_0(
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
                Self::reduce_Expr_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce__StmtPlusInner4_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize => {
                Self::reduce__StmtPlusInner4_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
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
            11usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777227u32),
            12usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554444u32),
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
            11usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| {
                        acc.wrapping_mul(31).wrapping_add(v)
                    };
                    __step(0u64, __elem)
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
            12usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |acc, v| {
                                acc.wrapping_mul(31).wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
        Ok(())
    }
}
::rusty_lr::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (CAmbigToken, "CAmbigToken", false, &
    ["%tokentype"]), (u64, "u64", false, & ["Expr", "Program", "Stmt", "Stmt+"]),
    (String, "String", false, & ["TypeName"])
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr::parser::table::FlatActions<
        ::rusty_lr::parser::table::StaticRules<u8, 2usize>,
        u8,
        12usize,
        7usize,
        false,
    >,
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
        rule_names: &[0, 1, 1, 1, 2, 3, 3, 3, 3, 3, 3, 4, 4, 5, 6],
        rule_lengths: &[1, 3, 4, 2, 1, 3, 3, 4, 3, 1, 1, 1, 2, 1, 3],
        shift_term_data: &[
            2147516427, 65536, 2147614721, 2147647490, 196613, 2147713025, 2147647490,
            262149, 2147713025, 2147647490, 262149, 327686, 2147844097, 2147647490,
            262149, 425987, 491524, 2147844097, 2147647490, 262149, 2147844097,
            2147647490, 262149, 425987, 425987, 491524, 589830, 655366, 2147844097,
            2147647490, 196613, 720899, 753668, 2147844097, 2147647490, 196613,
            2147844097, 2147647490, 196613, 720899, 2148335626, 720899, 753668, 1015815,
            65536, 2147614721, 2147647490, 196613,
        ],
        shift_term_offsets: &[
            0, 1, 5, 5, 5, 5, 5, 8, 8, 11, 12, 15, 15, 17, 20, 20, 23, 24, 27, 27, 28,
            31, 33, 36, 39, 40, 41, 41, 41, 41, 41, 44, 44, 48, 48, 48,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2148302848, 2148368385, 2148401154, 2148466691, 2148532228, 2148597765,
            2148106242, 2148040707, 2147778562, 2148040707, 2147876867, 2147942403,
            2148007939, 2148171779, 2147942403, 2148270083, 2148564993, 2148401154,
            2148466691,
        ],
        shift_nonterm_offsets: &[
            0, 0, 6, 6, 6, 6, 6, 8, 8, 10, 10, 11, 11, 11, 12, 12, 13, 13, 13, 13, 13,
            14, 14, 15, 16, 16, 16, 16, 16, 16, 16, 16, 16, 19, 19, 19,
        ],
        reduce_data: &[
            0, 1, 1, 1, 1, 1, 2, 1, 1, 5, 1, 1, 10, 1, 1, 3, 2, 4, 9, 4, 1, 9, 7, 1, 9,
            3, 1, 10, 4, 1, 10, 6, 1, 10, 7, 1, 10, 3, 1, 9, 4, 1, 9, 6, 2, 4, 9, 3, 1,
            9, 4, 1, 9, 6, 1, 9, 7, 1, 9, 3, 1, 7, 4, 1, 7, 6, 1, 7, 3, 1, 6, 4, 1, 6, 6,
            1, 6, 7, 1, 6, 4, 1, 5, 6, 1, 5, 3, 1, 8, 4, 1, 8, 6, 1, 8, 7, 1, 8, 3, 1, 7,
            4, 1, 7, 7, 1, 7, 4, 1, 5, 7, 1, 5, 0, 1, 11, 1, 1, 11, 2, 1, 11, 5, 1, 11,
            10, 1, 11, 0, 1, 2, 1, 1, 2, 2, 1, 2, 5, 1, 2, 10, 1, 2, 0, 1, 3, 1, 1, 3, 2,
            1, 3, 5, 1, 3, 10, 1, 3, 10, 1, 13, 0, 1, 12, 1, 1, 12, 2, 1, 12, 5, 1, 12,
            10, 1, 12, 10, 1, 0,
        ],
        reduce_offsets: &[
            0, 0, 0, 0, 15, 25, 37, 37, 47, 47, 47, 47, 59, 68, 68, 80, 80, 86, 86, 98,
            98, 98, 107, 107, 107, 113, 113, 113, 128, 128, 143, 143, 158, 161, 176, 179,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = CAmbigToken;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u8;
    type ReduceRules = ::rusty_lr::parser::table::StaticRules<u8, 2usize>;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CONFLICTS: bool = true;
    const HAS_CHAINS: bool = true;
    const HAS_TERMINAL_FOLDS: bool = false;
    const DIRECT: Option<::rusty_lr::parser::table::DirectTables> = {
        static ACTIONS: [u32; 420usize] = Parser::__ROWS.actions::<420usize>(12usize);
        static GOTOS: [u16; 245usize] = Parser::__ROWS.gotos::<245usize>(7usize);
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
            }; 15usize];
            let mut i = 0;
            while i < 15usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 35usize];
            states[26usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[2, 3, 2, 28, 29, 3];
            const STEPS: &[u16] = &[32769, 7, 3, 32769, 7];
            let mut steps = [ChainStep {
                expected: TerminalClasses::from_usize(0),
                target: ShiftTarget::new(0, false),
                next_offset: 0,
            }; 5usize];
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
                                let mut values = [const { None }; 420usize];
                                values[11] = Some(
                                    TermAction::Shift(ShiftTarget::new(1, true)),
                                );
                                values[12] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[13] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[14] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[17] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[36] = Some(
                                    TermAction::Reduce(StaticRules([1, 0], 1)),
                                );
                                values[37] = Some(
                                    TermAction::Reduce(StaticRules([1, 0], 1)),
                                );
                                values[38] = Some(
                                    TermAction::Reduce(StaticRules([1, 0], 1)),
                                );
                                values[41] = Some(
                                    TermAction::Reduce(StaticRules([1, 0], 1)),
                                );
                                values[46] = Some(
                                    TermAction::Reduce(StaticRules([1, 0], 1)),
                                );
                                values[51] = Some(
                                    TermAction::Reduce(StaticRules([4, 9], 2)),
                                );
                                values[52] = Some(
                                    TermAction::Reduce(StaticRules([9, 0], 1)),
                                );
                                values[55] = Some(
                                    TermAction::Reduce(StaticRules([9, 0], 1)),
                                );
                                values[63] = Some(
                                    TermAction::Reduce(StaticRules([10, 0], 1)),
                                );
                                values[64] = Some(
                                    TermAction::Reduce(StaticRules([10, 0], 1)),
                                );
                                values[66] = Some(
                                    TermAction::Reduce(StaticRules([10, 0], 1)),
                                );
                                values[67] = Some(
                                    TermAction::Reduce(StaticRules([10, 0], 1)),
                                );
                                values[73] = Some(
                                    TermAction::Shift(ShiftTarget::new(7, true)),
                                );
                                values[74] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[77] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[87] = Some(
                                    TermAction::Reduce(StaticRules([9, 0], 1)),
                                );
                                values[88] = Some(
                                    TermAction::Reduce(StaticRules([9, 0], 1)),
                                );
                                values[90] = Some(
                                    TermAction::Reduce(StaticRules([4, 9], 2)),
                                );
                                values[97] = Some(
                                    TermAction::Shift(ShiftTarget::new(7, true)),
                                );
                                values[98] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[101] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[114] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[121] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[122] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[125] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[135] = Some(
                                    TermAction::Reduce(StaticRules([9, 0], 1)),
                                );
                                values[136] = Some(
                                    TermAction::Reduce(StaticRules([9, 0], 1)),
                                );
                                values[138] = Some(
                                    TermAction::Reduce(StaticRules([9, 0], 1)),
                                );
                                values[139] = Some(
                                    TermAction::Reduce(StaticRules([9, 0], 1)),
                                );
                                values[147] = Some(
                                    TermAction::ReduceThenShift(
                                        ShiftTarget::new(13, false),
                                        StaticRules([7, 0], 1),
                                    ),
                                );
                                values[148] = Some(
                                    TermAction::ReduceThenShift(
                                        ShiftTarget::new(15, false),
                                        StaticRules([7, 0], 1),
                                    ),
                                );
                                values[150] = Some(
                                    TermAction::Reduce(StaticRules([7, 0], 1)),
                                );
                                values[157] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[158] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[161] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[171] = Some(
                                    TermAction::Reduce(StaticRules([6, 0], 1)),
                                );
                                values[172] = Some(
                                    TermAction::Reduce(StaticRules([6, 0], 1)),
                                );
                                values[174] = Some(
                                    TermAction::Reduce(StaticRules([6, 0], 1)),
                                );
                                values[175] = Some(
                                    TermAction::Reduce(StaticRules([6, 0], 1)),
                                );
                                values[181] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[182] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[185] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[195] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[196] = Some(
                                    TermAction::Reduce(StaticRules([5, 0], 1)),
                                );
                                values[198] = Some(
                                    TermAction::Reduce(StaticRules([5, 0], 1)),
                                );
                                values[207] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[208] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[210] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[219] = Some(
                                    TermAction::Reduce(StaticRules([8, 0], 1)),
                                );
                                values[220] = Some(
                                    TermAction::Reduce(StaticRules([8, 0], 1)),
                                );
                                values[222] = Some(
                                    TermAction::Reduce(StaticRules([8, 0], 1)),
                                );
                                values[223] = Some(
                                    TermAction::Reduce(StaticRules([8, 0], 1)),
                                );
                                values[234] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[241] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[242] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[245] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[255] = Some(
                                    TermAction::ReduceThenShift(
                                        ShiftTarget::new(22, false),
                                        StaticRules([7, 0], 1),
                                    ),
                                );
                                values[256] = Some(
                                    TermAction::ReduceThenShift(
                                        ShiftTarget::new(23, false),
                                        StaticRules([7, 0], 1),
                                    ),
                                );
                                values[259] = Some(
                                    TermAction::Reduce(StaticRules([7, 0], 1)),
                                );
                                values[265] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[266] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[269] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[277] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[278] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[281] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[291] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[292] = Some(
                                    TermAction::Reduce(StaticRules([5, 0], 1)),
                                );
                                values[295] = Some(
                                    TermAction::Reduce(StaticRules([5, 0], 1)),
                                );
                                values[310] = Some(
                                    TermAction::Shift(ShiftTarget::new(26, true)),
                                );
                                values[324] = Some(
                                    TermAction::Reduce(StaticRules([11, 0], 1)),
                                );
                                values[325] = Some(
                                    TermAction::Reduce(StaticRules([11, 0], 1)),
                                );
                                values[326] = Some(
                                    TermAction::Reduce(StaticRules([11, 0], 1)),
                                );
                                values[329] = Some(
                                    TermAction::Reduce(StaticRules([11, 0], 1)),
                                );
                                values[334] = Some(
                                    TermAction::Reduce(StaticRules([11, 0], 1)),
                                );
                                values[348] = Some(
                                    TermAction::Reduce(StaticRules([2, 0], 1)),
                                );
                                values[349] = Some(
                                    TermAction::Reduce(StaticRules([2, 0], 1)),
                                );
                                values[350] = Some(
                                    TermAction::Reduce(StaticRules([2, 0], 1)),
                                );
                                values[353] = Some(
                                    TermAction::Reduce(StaticRules([2, 0], 1)),
                                );
                                values[358] = Some(
                                    TermAction::Reduce(StaticRules([2, 0], 1)),
                                );
                                values[363] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[364] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[367] = Some(
                                    TermAction::Shift(ShiftTarget::new(31, false)),
                                );
                                values[372] = Some(
                                    TermAction::Reduce(StaticRules([3, 0], 1)),
                                );
                                values[373] = Some(
                                    TermAction::Reduce(StaticRules([3, 0], 1)),
                                );
                                values[374] = Some(
                                    TermAction::Reduce(StaticRules([3, 0], 1)),
                                );
                                values[377] = Some(
                                    TermAction::Reduce(StaticRules([3, 0], 1)),
                                );
                                values[382] = Some(
                                    TermAction::Reduce(StaticRules([3, 0], 1)),
                                );
                                values[384] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[385] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[386] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[389] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[394] = Some(
                                    TermAction::Reduce(StaticRules([13, 0], 1)),
                                );
                                values[396] = Some(
                                    TermAction::Reduce(StaticRules([12, 0], 1)),
                                );
                                values[397] = Some(
                                    TermAction::Reduce(StaticRules([12, 0], 1)),
                                );
                                values[398] = Some(
                                    TermAction::Reduce(StaticRules([12, 0], 1)),
                                );
                                values[401] = Some(
                                    TermAction::Reduce(StaticRules([12, 0], 1)),
                                );
                                values[406] = Some(
                                    TermAction::Reduce(StaticRules([12, 0], 1)),
                                );
                                values[418] = Some(
                                    TermAction::Reduce(StaticRules([0, 0], 1)),
                                );
                                values
                            },
                            spans: &[],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 245usize];
                                values[7] = Some(ShiftTarget::new(25, true));
                                values[8] = Some(ShiftTarget::new(27, true));
                                values[9] = Some(ShiftTarget::new(28, true));
                                values[10] = Some(ShiftTarget::new(30, true));
                                values[11] = Some(ShiftTarget::new(32, true));
                                values[12] = Some(ShiftTarget::new(34, true));
                                values[44] = Some(ShiftTarget::new(19, true));
                                values[45] = Some(ShiftTarget::new(17, true));
                                values[58] = Some(ShiftTarget::new(9, true));
                                values[59] = Some(ShiftTarget::new(17, true));
                                values[73] = Some(ShiftTarget::new(12, true));
                                values[94] = Some(ShiftTarget::new(14, true));
                                values[108] = Some(ShiftTarget::new(16, true));
                                values[143] = Some(ShiftTarget::new(21, true));
                                values[157] = Some(ShiftTarget::new(14, true));
                                values[164] = Some(ShiftTarget::new(24, true));
                                values[225] = Some(ShiftTarget::new(33, true));
                                values[226] = Some(ShiftTarget::new(28, true));
                                values[227] = Some(ShiftTarget::new(30, true));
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
        