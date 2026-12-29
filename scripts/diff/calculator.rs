
// ================================User Codes Begin================================
#[derive(Debug, Clone, Copy)]
pub enum Token {
    Num(i32),
    Plus,
    Star,
    LParen,
    RParen,
}

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 6
# of states: 14

0: A -> A plus A
1: A -> M
2: M -> M star M
3: M -> P
4: P -> num
5: P -> lparen E rparen
6: E -> A
7: Augmented -> VirtualStart(0) E eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
///Parse `E` with `EContext::new(data)` for `Global` or `EContext::new_in(data, allocator)` for an explicit allocator. Use `try_new` or `try_new_in` to handle allocation failures during construction. See [`ParseError`] and [`EDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type EContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = EDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
/// Depth-first parsing context. The allocator can be a borrowed handle.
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
    Token,
    ::rusty_lr::DefaultLocation,
    String,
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
    num,
    plus,
    star,
    lparen,
    rparen,
    __rustylr_other_terminals,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 9usize, "Terminal class index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::rusty_lr::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = Token;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::num => "num",
            TerminalClasses::plus => "plus",
            TerminalClasses::star => "star",
            TerminalClasses::lparen => "lparen",
            TerminalClasses::rparen => "rparen",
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
            Token::Num(_) => TerminalClasses::num,
            Token::Plus => TerminalClasses::plus,
            Token::Star => TerminalClasses::star,
            Token::LParen => TerminalClasses::lparen,
            Token::RParen => TerminalClasses::rparen,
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
    A,
    M,
    P,
    E,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 5usize, "Non-terminal index out of bounds");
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
            NonTerminals::A => "A",
            NonTerminals::M => "M",
            NonTerminals::P => "P",
            NonTerminals::E => "E",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::A => None,
            NonTerminals::M => None,
            NonTerminals::P => None,
            NonTerminals::E => None,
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
pub type __Data<__RustyLRAllocator> = __RustyLRData<__RustyLRAllocator, Token, i32>;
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
pub struct EExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for EExtracter {
    type StartType = i32;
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
        mut M: i32,
        __rustylr_allocator: __RustyLRAllocator,
        data: &mut i32,
    ) -> Result<i32, String> {
        Ok({ M * 1 })
    }
    #[inline(always)]
    fn __take__terminals<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Token {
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
    ///A -> A plus A
    #[inline]
    fn reduce_A_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<String>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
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
        let mut a2 = Self::__take__variant1::<false>(__data_stack);
        let mut plus = Self::__take__terminals::<false>(__data_stack);
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, String> {
            Ok({
                println!("{:?} {:?} {:?}", A, plus, a2);
                *data += 1;
                A + a2
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///M -> M star M
    #[inline]
    fn reduce_M_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<String>> {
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
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        let __rustylr_data_0 = Self::custom_reduce_action_0(
                __rustylr_data_0,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        let mut M_optim = __rustylr_data_0;
        let __rustylr_data_2 = Self::custom_reduce_action_0(
                __rustylr_data_2,
                __rustylr_allocator,
                data,
            )
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        let mut m2 = __rustylr_data_2;
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, String> { Ok({ M_optim * m2 }) })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///P -> num
    #[inline]
    fn reduce_P_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<String>> {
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
        let mut num = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, String> {
            Ok({
                if let Token::Num(n) = num {
                    n
                } else {
                    return Err(format!("{:?}", num));
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///P -> lparen E rparen
    #[inline]
    fn reduce_P_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut i32,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<String>> {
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
        let mut E = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = E;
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
    type Term = Token;
    type NonTerm = NonTerminals;
    type ReduceActionError = String;
    type UserData = i32;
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
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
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
                    2usize => {
                        match class {
                            1usize | 2usize | 4usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 8usize {
                                    32777usize
                                } else {
                                    32775usize
                                });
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
                    3usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                {
                                    values.push_value(Self::new_empty())?;
                                    states.push_value(I::from_usize_unchecked(3usize))?;
                                }
                                loop {
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 3usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        values.push_value(Self::new_empty())?;
                                        states.push_value(I::from_usize_unchecked(3usize))?;
                                    }
                                }
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    4usize => {
                        match class {
                            1usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(5usize))?;
                                state = 5usize;
                                break;
                            }
                            4usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 3usize {
                                    32778usize
                                } else {
                                    32780usize
                                });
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
                    5usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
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
                    6usize => {
                        match class {
                            1usize | 4usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 5usize {
                                    32774usize
                                } else {
                                    32772usize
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
                                let dest = if cell == 32772usize && matches!(class, 4usize)
                                {
                                    let cell = (if base == 3usize {
                                        32778usize
                                    } else {
                                        32780usize
                                    });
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
                                    cell & 0x7fff
                                } else {
                                    dest
                                };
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
                            1usize | 4usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 5usize {
                                    32774usize
                                } else {
                                    32772usize
                                });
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
                                let dest = if cell == 32772usize && matches!(class, 4usize)
                                {
                                    let cell = (if base == 3usize {
                                        32778usize
                                    } else {
                                        32780usize
                                    });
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
                                    cell & 0x7fff
                                } else {
                                    dest
                                };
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
                    8usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                state = 2usize;
                                break;
                            }
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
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
                    9usize => {
                        match class {
                            1usize | 2usize | 4usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 8usize {
                                    32777usize
                                } else {
                                    32775usize
                                });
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
                                let dest = if cell == 32775usize
                                    && matches!(class, 1usize | 4usize)
                                {
                                    let cell = (if base == 5usize {
                                        32774usize
                                    } else {
                                        32772usize
                                    });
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
                                    cell & 0x7fff
                                } else {
                                    dest
                                };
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
                    10usize => {
                        match class {
                            4usize => {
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
                    11usize => {
                        match class {
                            1usize | 2usize | 4usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 8usize {
                                    32777usize
                                } else {
                                    32775usize
                                });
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
                Self::reduce_A_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_M_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_P_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_P_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            1usize | 6usize => {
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
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr::parser::table::PackedActions<u8, 9usize, 5usize>,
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
        rule_names: &[0, 0, 1, 1, 2, 2, 3, 4],
        rule_lengths: &[3, 1, 3, 1, 1, 3, 1, 3],
        shift_term_data: &[
            2147516424, 2147549184, 98307, 2147549184, 98307, 2147647489, 2147549184,
            98307, 262146, 2147549184, 98307, 360452, 2147909639,
        ],
        shift_term_offsets: &[0, 1, 3, 3, 5, 6, 8, 8, 9, 11, 11, 12, 12, 13, 13],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2147614720, 2147713025, 2147713026, 2147876867, 2147614720, 2147713025,
            2147713026, 2147811331, 2147680256, 2147713025, 2147713026, 2147778561,
            2147778562,
        ],
        shift_nonterm_offsets: &[0, 0, 4, 4, 8, 8, 11, 11, 11, 13, 13, 13, 13, 13, 13],
        reduce_data: &[
            1, 1, 4, 2, 1, 4, 4, 1, 4, 7, 1, 4, 4, 1, 6, 7, 1, 6, 1, 1, 0, 4, 1, 0, 7, 1,
            0, 1, 1, 1, 4, 1, 1, 7, 1, 1, 1, 1, 2, 2, 1, 2, 4, 1, 2, 7, 1, 2, 1, 1, 5, 2,
            1, 5, 4, 1, 5, 7, 1, 5,
        ],
        reduce_offsets: &[0, 0, 0, 12, 12, 18, 18, 27, 36, 36, 48, 48, 60, 60, 60],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = Token;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u8;
    type ReduceRules = u8;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CONFLICTS: bool = false;
    const HAS_CHAINS: bool = false;
    const HAS_TERMINAL_FOLDS: bool = false;
    #[inline(always)]
    fn default_reduction(state: usize, class: Self::TermClass) -> Option<usize> {
        static MASKS: [u64; 14usize] = [
            0u64, 0u64, 150u64, 0u64, 0u64, 0u64, 146u64, 0u64, 0u64, 150u64, 0u64,
            150u64, 0u64, 0u64,
        ];
        static RULES: [u16; 14usize] = [
            0u16, 0u16, 5u16, 0u16, 0u16, 0u16, 1u16, 0u16, 0u16, 3u16, 0u16, 6u16, 0u16,
            0u16,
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
        static ACTIONS: [u32; 126usize] = Parser::__ROWS.actions::<126usize>(9usize);
        static GOTOS: [u16; 70usize] = Parser::__ROWS.gotos::<70usize>(5usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 9usize,
            goto_width: 5usize,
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
            }; 8usize];
            let mut i = 0;
            while i < 8usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 14usize];
            states[13usize] = StaticState::Accept;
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
                        let mut ids = [0; 8usize];
                        let mut i = 0;
                        while i < 8usize {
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
        (5, 1, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (2, 1, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (5, 1, 0)
    }
}

// ==============================Generated Codes End===============================
        