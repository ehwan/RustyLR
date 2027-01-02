
// ================================User Codes Begin================================
use crate::tokens::CAmbigToken;
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Prefix {
    hash: u64,
    names: Vec<String>,
}
#[derive(Clone, Debug)]
pub struct Summary {
    hash: u64,
    checks: Vec<(String, bool)>,
    definition: Option<String>,
}
impl Summary {
    fn value(hash: u64) -> Self {
        Self {
            hash,
            checks: vec![],
            definition: None,
        }
    }
    fn typed(ty: String, hash: u64) -> Self {
        Self {
            checks: vec![(ty, true)],
            ..Self::value(hash)
        }
    }
    fn binary(mut self, right: Self, hash: u64) -> Self {
        self.hash = hash;
        self.checks.extend(right.checks);
        self
    }
}
impl Prefix {
    fn append(mut self, stmt: Summary, strict: bool) -> Result<Self, u8> {
        if strict
            && stmt
                .checks
                .iter()
                .any(|(name, is_type)| self.names.contains(name) != *is_type)
        {
            return Err(1);
        }
        if let Some(name) = stmt.definition {
            self.names.push(name);
        }
        self.hash = self.hash.wrapping_mul(31).wrapping_add(stmt.hash);
        Ok(self)
    }
}

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 9
# of states: 38

0: Program -> Loose
1: Strict -> Checked
2: Loose -> Stmt
3: Loose -> Loose Stmt
4: Checked -> Stmt
5: Checked -> Checked Stmt
6: Stmt -> kw_typedef ident semi
7: Stmt -> TypeName star ident semi
8: Stmt -> Expr semi
9: TypeName -> ident
10: Expr -> Expr plus Expr
11: Expr -> Expr star Expr
12: Expr -> lparen TypeName rparen Expr
13: Expr -> lparen Expr rparen
14: Expr -> ident
15: Expr -> int_lit
16: Augmented -> VirtualStart(0) Strict eof
17: Augmented -> VirtualStart(1) Program eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
/**Parse `Strict` from an iterator of `CAmbigToken` tokens.

`StrictContext::new().parse(input)` returns the first successful value or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `u64`
- **Location** `::rusty_lr::DefaultLocation`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. `default()` is equivalent. `new_in(allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
#[allow(non_camel_case_types, dead_code)]
pub type StrictContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = StrictDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
///Depth-first context for [`StrictContext`]. The allocator can be a borrowed handle.
pub type StrictDfsContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    __Data<__RustyLRAllocator>,
    StrictExtracter,
    u8,
    2usize,
    {
        <Data as ::rusty_lr::parser::semantic_value::SemanticValue>::HAS_LIST_FOLDS
            as usize
    },
>;
/**Parse `Program` from an iterator of `CAmbigToken` tokens.

`ProgramContext::new().parse(input)` returns the first successful value or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `u64`
- **Location** `::rusty_lr::DefaultLocation`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. `default()` is equivalent. `new_in(allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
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
/// Call `reset()` before reusing the context.
pub type ParseError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::Failure<
    SyntaxError<__RustyLRAllocator>,
>;
#[allow(unused_imports)]
use ::rusty_lr::parser::allocation::PushValue as _;
#[allow(dead_code)]
/**Diagnostics carried by `Failure::Syntax` in [`ParseError`].

At a failing position, `term()` identifies the `CAmbigToken` token or EOF. `location()` borrows the location of type `::rusty_lr::DefaultLocation`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `u8`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    CAmbigToken,
    ::rusty_lr::DefaultLocation,
    u8,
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
    VirtualStart1,
}
impl TerminalClasses {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 13usize, "Terminal class index out of bounds");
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
            TerminalClasses::VirtualStart1 => "virtual_start",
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
            1u32 => Self::VirtualStart1,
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
    Strict,
    Loose,
    Checked,
    Stmt,
    TypeName,
    Expr,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 8usize, "Non-terminal index out of bounds");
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
            NonTerminals::Strict => "Strict",
            NonTerminals::Loose => "Loose",
            NonTerminals::Checked => "Checked",
            NonTerminals::Stmt => "Stmt",
            NonTerminals::TypeName => "TypeName",
            NonTerminals::Expr => "Expr",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Program => None,
            NonTerminals::Strict => None,
            NonTerminals::Loose => None,
            NonTerminals::Checked => None,
            NonTerminals::Stmt => None,
            NonTerminals::TypeName => None,
            NonTerminals::Expr => None,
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
    __RustyLRData4,
> {
    __Allocator(
        ::core::convert::Infallible,
        ::core::marker::PhantomData<__RustyLRAllocator>,
    ),
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    __variant2(__RustyLRData2),
    __variant3(__RustyLRData3),
    __variant4(__RustyLRData4),
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<
    __RustyLRAllocator,
    CAmbigToken,
    u64,
    Prefix,
    Summary,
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
            Self::__variant3(..) => f.write_str(stringify!(__variant3)),
            Self::__variant4(..) => f.write_str(stringify!(__variant4)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct StrictExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for StrictExtracter {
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
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct ProgramExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for ProgramExtracter {
    type StartType = u64;
    const BRANCH_INDEX: u32 = 1u32;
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
    ) -> Prefix {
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
    ) -> Summary {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant3(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant4<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> String {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant4(value) = slot else { unreachable!() };
        value
    }
    ///Program -> Loose
    #[inline]
    fn reduce_Program_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut Loose = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, u8> { Ok({ Loose.hash }) })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Strict -> Checked
    #[inline]
    fn reduce_Strict_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut Checked = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, u8> { Ok({ Checked.hash }) })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Loose -> Stmt
    #[inline]
    fn reduce_Loose_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut Stmt = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Prefix, u8> {
            Ok({ Prefix::default().append(Stmt, false)? })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///Loose -> Loose Stmt
    #[inline]
    fn reduce_Loose_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut Stmt = Self::__take__variant3::<false>(__data_stack);
        let mut Loose = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Prefix, u8> { Ok({ Loose.append(Stmt, false)? }) })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///Checked -> Stmt
    #[inline]
    fn reduce_Checked_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut Stmt = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Prefix, u8> {
            Ok({ Prefix::default().append(Stmt, true)? })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///Checked -> Checked Stmt
    #[inline]
    fn reduce_Checked_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut Stmt = Self::__take__variant3::<false>(__data_stack);
        let mut Checked = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Prefix, u8> { Ok({ Checked.append(Stmt, true)? }) })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///Stmt -> kw_typedef ident semi
    #[inline]
    fn reduce_Stmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Summary, u8> {
            Ok({
                let CAmbigToken::Ident(name) = name else { unreachable!() };
                Summary {
                    definition: Some(name.clone()),
                    ..Summary::value((name.len() as u64).wrapping_add(1001))
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Stmt -> TypeName star ident semi
    #[inline]
    fn reduce_Stmt_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut var = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ty = Self::__take__variant4::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Summary, u8> {
            Ok({
                let CAmbigToken::Ident(var) = var else { unreachable!() };
                let hash = (ty.len() as u64)
                    .wrapping_mul(17)
                    .wrapping_add(var.len() as u64)
                    .wrapping_add(2002);
                Summary::typed(ty, hash)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Stmt -> Expr semi
    #[inline]
    fn reduce_Stmt_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut mut_e = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Summary, u8> {
            Ok({
                let mut e = mut_e;
                e.hash = e.hash.wrapping_add(3003);
                e
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///TypeName -> ident
    #[inline]
    fn reduce_TypeName_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<String, u8> {
            Ok({
                let CAmbigToken::Ident(name) = name else { unreachable!() };
                name
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant4(__res);
        Ok(())
    }
    ///Expr -> Expr plus Expr
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Summary, u8> {
            Ok({
                let hash = a.hash.wrapping_add(b.hash).wrapping_add(1);
                a.binary(b, hash)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Expr -> Expr star Expr
    #[inline]
    fn reduce_Expr_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Summary, u8> {
            Ok({
                let hash = a.hash.wrapping_mul(b.hash).wrapping_add(3);
                a.binary(b, hash)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Expr -> lparen TypeName rparen Expr
    #[inline]
    fn reduce_Expr_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        let mut e = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ty = Self::__take__variant4::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Summary, u8> {
            Ok({
                let hash = (ty.len() as u64).wrapping_mul(13).wrapping_add(e.hash);
                Summary::typed(ty, 0).binary(e, hash)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Expr -> lparen Expr rparen
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut e = Self::__take__variant3::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = e;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Expr -> ident
    #[inline]
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Summary, u8> {
            Ok({
                let CAmbigToken::Ident(name) = name else { unreachable!() };
                let hash = name
                    .bytes()
                    .fold(0u64, |acc, b| acc.wrapping_mul(7).wrapping_add(b as u64));
                Summary {
                    checks: vec![(name, false)],
                    ..Summary::value(hash)
                }
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Expr -> int_lit
    #[inline]
    fn reduce_Expr_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<u8>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut n = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<Summary, u8> {
            Ok({
                let CAmbigToken::Int(v) = n else { unreachable!() };
                Summary::value(v as u64)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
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
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant4(__value) => {
                    Self::__variant4(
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
    type Location = ::rusty_lr::DefaultLocation;
    const ELIDE_NOOP_LOCATION_STACK: bool = <::rusty_lr::DefaultLocation as ::rusty_lr::Location>::IS_NOOP;
    const MOVE_UNIT_LOCATION: bool = true;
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
        location0: &Self::Location,
    ) -> Result<(), ::rusty_lr::parser::Failure<Self::ReduceActionError>> {
        match rule_index {
            0usize => {
                Self::reduce_Program_0(data_stack, location_stack, push_data, location0)
            }
            1usize => {
                Self::reduce_Strict_0(data_stack, location_stack, push_data, location0)
            }
            2usize => {
                Self::reduce_Loose_0(data_stack, location_stack, push_data, location0)
            }
            3usize => {
                Self::reduce_Loose_1(data_stack, location_stack, push_data, location0)
            }
            4usize => {
                Self::reduce_Checked_0(data_stack, location_stack, push_data, location0)
            }
            5usize => {
                Self::reduce_Checked_1(data_stack, location_stack, push_data, location0)
            }
            6usize => {
                Self::reduce_Stmt_0(data_stack, location_stack, push_data, location0)
            }
            7usize => {
                Self::reduce_Stmt_1(data_stack, location_stack, push_data, location0)
            }
            8usize => {
                Self::reduce_Stmt_2(data_stack, location_stack, push_data, location0)
            }
            9usize => {
                Self::reduce_TypeName_0(data_stack, location_stack, push_data, location0)
            }
            10usize => {
                Self::reduce_Expr_0(data_stack, location_stack, push_data, location0)
            }
            11usize => {
                Self::reduce_Expr_1(data_stack, location_stack, push_data, location0)
            }
            12usize => {
                Self::reduce_Expr_2(data_stack, location_stack, push_data, location0)
            }
            13usize => {
                Self::reduce_Expr_3(data_stack, location_stack, push_data, location0)
            }
            14usize => {
                Self::reduce_Expr_4(data_stack, location_stack, push_data, location0)
            }
            15usize => {
                Self::reduce_Expr_5(data_stack, location_stack, push_data, location0)
            }
            _ => {
                unreachable!("Invalid Rule: {}", rule_index);
            }
        }
    }
}
::rusty_lr::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (CAmbigToken, "CAmbigToken", false, &
    ["%tokentype"]), (u64, "u64", false, & ["Program", "Strict"]), (Prefix, "Prefix",
    false, & ["Checked", "Loose"]), (Summary, "Summary", false, & ["Expr", "Stmt"]),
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
        13usize,
        8usize,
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
        rule_names: &[0, 1, 2, 2, 3, 3, 4, 4, 4, 5, 6, 6, 6, 6, 6, 6, 7, 7],
        rule_lengths: &[1, 1, 1, 2, 1, 2, 3, 4, 2, 1, 3, 3, 4, 3, 1, 1, 3, 3],
        shift_term_data: &[
            2147516427, 2148597772, 65536, 2147614721, 2147647490, 196613, 2147713025,
            2147647490, 262149, 2147713025, 2147647490, 262149, 327686, 2147844097,
            2147647490, 262149, 425987, 491524, 2147844097, 2147647490, 262149,
            2147844097, 2147647490, 262149, 425987, 425987, 491524, 589830, 655366,
            2147844097, 2147647490, 196613, 720899, 753668, 2147844097, 2147647490,
            196613, 2147844097, 2147647490, 196613, 720899, 2148335626, 65536,
            2147614721, 2147647490, 196613, 720899, 753668, 1048583, 65536, 2147614721,
            2147647490, 196613, 65536, 2147614721, 2147647490, 196613,
        ],
        shift_term_offsets: &[
            0, 2, 6, 6, 6, 6, 6, 9, 9, 12, 13, 16, 16, 18, 21, 21, 24, 25, 28, 28, 29,
            32, 34, 37, 40, 41, 42, 42, 46, 46, 46, 46, 49, 49, 49, 53, 57, 57, 57,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2148302849, 2148368387, 2148564996, 2148433925, 2148499462, 2148106245,
            2148040710, 2147778565, 2148040710, 2147876870, 2147942406, 2148007942,
            2148171782, 2147942406, 2148270086, 2148401156, 2148433925, 2148499462,
            2148302848, 2148630530, 2148696068, 2148433925, 2148499462, 2148663300,
            2148433925, 2148499462,
        ],
        shift_nonterm_offsets: &[
            0, 0, 5, 5, 5, 5, 5, 7, 7, 9, 9, 10, 10, 10, 11, 11, 12, 12, 12, 12, 12, 13,
            13, 14, 15, 15, 15, 15, 18, 18, 18, 18, 18, 18, 18, 23, 26, 26, 26,
        ],
        reduce_data: &[
            0, 1, 6, 1, 1, 6, 2, 1, 6, 5, 1, 6, 10, 1, 6, 3, 2, 9, 14, 4, 1, 14, 7, 1,
            14, 3, 1, 15, 4, 1, 15, 6, 1, 15, 7, 1, 15, 3, 1, 14, 4, 1, 14, 6, 2, 9, 14,
            3, 1, 14, 4, 1, 14, 6, 1, 14, 7, 1, 14, 3, 1, 12, 4, 1, 12, 6, 1, 12, 3, 1,
            11, 4, 1, 11, 6, 1, 11, 7, 1, 11, 4, 1, 10, 6, 1, 10, 3, 1, 13, 4, 1, 13, 6,
            1, 13, 7, 1, 13, 3, 1, 12, 4, 1, 12, 7, 1, 12, 4, 1, 10, 7, 1, 10, 10, 1, 1,
            0, 1, 5, 1, 1, 5, 2, 1, 5, 5, 1, 5, 10, 1, 5, 0, 1, 7, 1, 1, 7, 2, 1, 7, 5,
            1, 7, 10, 1, 7, 0, 1, 8, 1, 1, 8, 2, 1, 8, 5, 1, 8, 10, 1, 8, 0, 1, 4, 1, 1,
            4, 2, 1, 4, 5, 1, 4, 10, 1, 4, 10, 1, 0, 0, 1, 3, 1, 1, 3, 2, 1, 3, 5, 1, 3,
            10, 1, 3, 0, 1, 2, 1, 1, 2, 2, 1, 2, 5, 1, 2, 10, 1, 2,
        ],
        reduce_offsets: &[
            0, 0, 0, 0, 15, 25, 37, 37, 47, 47, 47, 47, 59, 68, 68, 80, 80, 86, 86, 98,
            98, 98, 107, 107, 107, 113, 113, 113, 116, 131, 131, 146, 146, 161, 176, 176,
            179, 194, 209,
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
        static ACTIONS: [u32; 494usize] = Parser::__ROWS.actions::<494usize>(13usize);
        static GOTOS: [u16; 304usize] = Parser::__ROWS.gotos::<304usize>(8usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 13usize,
            goto_width: 8usize,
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
            }; 18usize];
            let mut i = 0;
            while i < 18usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 38usize];
            states[26usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[2, 3, 2, 29, 30, 3];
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
                                let mut values = [const { None }; 494usize];
                                values[11] = Some(
                                    TermAction::Shift(ShiftTarget::new(1, true)),
                                );
                                values[12] = Some(
                                    TermAction::Shift(ShiftTarget::new(34, true)),
                                );
                                values[13] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[14] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[15] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[18] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[39] = Some(
                                    TermAction::Reduce(StaticRules([6, 0], 1)),
                                );
                                values[40] = Some(
                                    TermAction::Reduce(StaticRules([6, 0], 1)),
                                );
                                values[41] = Some(
                                    TermAction::Reduce(StaticRules([6, 0], 1)),
                                );
                                values[44] = Some(
                                    TermAction::Reduce(StaticRules([6, 0], 1)),
                                );
                                values[49] = Some(
                                    TermAction::Reduce(StaticRules([6, 0], 1)),
                                );
                                values[55] = Some(
                                    TermAction::Reduce(StaticRules([9, 14], 2)),
                                );
                                values[56] = Some(
                                    TermAction::Reduce(StaticRules([14, 0], 1)),
                                );
                                values[59] = Some(
                                    TermAction::Reduce(StaticRules([14, 0], 1)),
                                );
                                values[68] = Some(
                                    TermAction::Reduce(StaticRules([15, 0], 1)),
                                );
                                values[69] = Some(
                                    TermAction::Reduce(StaticRules([15, 0], 1)),
                                );
                                values[71] = Some(
                                    TermAction::Reduce(StaticRules([15, 0], 1)),
                                );
                                values[72] = Some(
                                    TermAction::Reduce(StaticRules([15, 0], 1)),
                                );
                                values[79] = Some(
                                    TermAction::Shift(ShiftTarget::new(7, true)),
                                );
                                values[80] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[83] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[94] = Some(
                                    TermAction::Reduce(StaticRules([14, 0], 1)),
                                );
                                values[95] = Some(
                                    TermAction::Reduce(StaticRules([14, 0], 1)),
                                );
                                values[97] = Some(
                                    TermAction::Reduce(StaticRules([9, 14], 2)),
                                );
                                values[105] = Some(
                                    TermAction::Shift(ShiftTarget::new(7, true)),
                                );
                                values[106] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[109] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[123] = Some(
                                    TermAction::Shift(ShiftTarget::new(10, false)),
                                );
                                values[131] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[132] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[135] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[146] = Some(
                                    TermAction::Reduce(StaticRules([14, 0], 1)),
                                );
                                values[147] = Some(
                                    TermAction::Reduce(StaticRules([14, 0], 1)),
                                );
                                values[149] = Some(
                                    TermAction::Reduce(StaticRules([14, 0], 1)),
                                );
                                values[150] = Some(
                                    TermAction::Reduce(StaticRules([14, 0], 1)),
                                );
                                values[159] = Some(
                                    TermAction::ReduceThenShift(
                                        ShiftTarget::new(13, false),
                                        StaticRules([12, 0], 1),
                                    ),
                                );
                                values[160] = Some(
                                    TermAction::ReduceThenShift(
                                        ShiftTarget::new(15, false),
                                        StaticRules([12, 0], 1),
                                    ),
                                );
                                values[162] = Some(
                                    TermAction::Reduce(StaticRules([12, 0], 1)),
                                );
                                values[170] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[171] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[174] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[185] = Some(
                                    TermAction::Reduce(StaticRules([11, 0], 1)),
                                );
                                values[186] = Some(
                                    TermAction::Reduce(StaticRules([11, 0], 1)),
                                );
                                values[188] = Some(
                                    TermAction::Reduce(StaticRules([11, 0], 1)),
                                );
                                values[189] = Some(
                                    TermAction::Reduce(StaticRules([11, 0], 1)),
                                );
                                values[196] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[197] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[200] = Some(
                                    TermAction::Shift(ShiftTarget::new(8, false)),
                                );
                                values[211] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[212] = Some(
                                    TermAction::Reduce(StaticRules([10, 0], 1)),
                                );
                                values[214] = Some(
                                    TermAction::Reduce(StaticRules([10, 0], 1)),
                                );
                                values[224] = Some(
                                    TermAction::Shift(ShiftTarget::new(13, false)),
                                );
                                values[225] = Some(
                                    TermAction::Shift(ShiftTarget::new(15, false)),
                                );
                                values[227] = Some(
                                    TermAction::Shift(ShiftTarget::new(18, false)),
                                );
                                values[237] = Some(
                                    TermAction::Reduce(StaticRules([13, 0], 1)),
                                );
                                values[238] = Some(
                                    TermAction::Reduce(StaticRules([13, 0], 1)),
                                );
                                values[240] = Some(
                                    TermAction::Reduce(StaticRules([13, 0], 1)),
                                );
                                values[241] = Some(
                                    TermAction::Reduce(StaticRules([13, 0], 1)),
                                );
                                values[253] = Some(
                                    TermAction::Shift(ShiftTarget::new(20, false)),
                                );
                                values[261] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[262] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[265] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[276] = Some(
                                    TermAction::ReduceThenShift(
                                        ShiftTarget::new(22, false),
                                        StaticRules([12, 0], 1),
                                    ),
                                );
                                values[277] = Some(
                                    TermAction::ReduceThenShift(
                                        ShiftTarget::new(23, false),
                                        StaticRules([12, 0], 1),
                                    ),
                                );
                                values[280] = Some(
                                    TermAction::Reduce(StaticRules([12, 0], 1)),
                                );
                                values[287] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[288] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[291] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[300] = Some(
                                    TermAction::Shift(ShiftTarget::new(11, true)),
                                );
                                values[301] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[304] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[315] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[316] = Some(
                                    TermAction::Reduce(StaticRules([10, 0], 1)),
                                );
                                values[319] = Some(
                                    TermAction::Reduce(StaticRules([10, 0], 1)),
                                );
                                values[335] = Some(
                                    TermAction::Shift(ShiftTarget::new(26, true)),
                                );
                                values[351] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[352] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[353] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[356] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[361] = Some(
                                    TermAction::Reduce(StaticRules([1, 0], 1)),
                                );
                                values[364] = Some(
                                    TermAction::Reduce(StaticRules([5, 0], 1)),
                                );
                                values[365] = Some(
                                    TermAction::Reduce(StaticRules([5, 0], 1)),
                                );
                                values[366] = Some(
                                    TermAction::Reduce(StaticRules([5, 0], 1)),
                                );
                                values[369] = Some(
                                    TermAction::Reduce(StaticRules([5, 0], 1)),
                                );
                                values[374] = Some(
                                    TermAction::Reduce(StaticRules([5, 0], 1)),
                                );
                                values[390] = Some(
                                    TermAction::Reduce(StaticRules([7, 0], 1)),
                                );
                                values[391] = Some(
                                    TermAction::Reduce(StaticRules([7, 0], 1)),
                                );
                                values[392] = Some(
                                    TermAction::Reduce(StaticRules([7, 0], 1)),
                                );
                                values[395] = Some(
                                    TermAction::Reduce(StaticRules([7, 0], 1)),
                                );
                                values[400] = Some(
                                    TermAction::Reduce(StaticRules([7, 0], 1)),
                                );
                                values[406] = Some(
                                    TermAction::Shift(ShiftTarget::new(22, false)),
                                );
                                values[407] = Some(
                                    TermAction::Shift(ShiftTarget::new(23, false)),
                                );
                                values[410] = Some(
                                    TermAction::Shift(ShiftTarget::new(32, false)),
                                );
                                values[416] = Some(
                                    TermAction::Reduce(StaticRules([8, 0], 1)),
                                );
                                values[417] = Some(
                                    TermAction::Reduce(StaticRules([8, 0], 1)),
                                );
                                values[418] = Some(
                                    TermAction::Reduce(StaticRules([8, 0], 1)),
                                );
                                values[421] = Some(
                                    TermAction::Reduce(StaticRules([8, 0], 1)),
                                );
                                values[426] = Some(
                                    TermAction::Reduce(StaticRules([8, 0], 1)),
                                );
                                values[429] = Some(
                                    TermAction::Reduce(StaticRules([4, 0], 1)),
                                );
                                values[430] = Some(
                                    TermAction::Reduce(StaticRules([4, 0], 1)),
                                );
                                values[431] = Some(
                                    TermAction::Reduce(StaticRules([4, 0], 1)),
                                );
                                values[434] = Some(
                                    TermAction::Reduce(StaticRules([4, 0], 1)),
                                );
                                values[439] = Some(
                                    TermAction::Reduce(StaticRules([4, 0], 1)),
                                );
                                values[442] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[443] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[444] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[447] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[455] = Some(
                                    TermAction::Shift(ShiftTarget::new(2, false)),
                                );
                                values[456] = Some(
                                    TermAction::Shift(ShiftTarget::new(4, true)),
                                );
                                values[457] = Some(
                                    TermAction::Shift(ShiftTarget::new(5, true)),
                                );
                                values[460] = Some(
                                    TermAction::Shift(ShiftTarget::new(6, false)),
                                );
                                values[465] = Some(
                                    TermAction::Reduce(StaticRules([0, 0], 1)),
                                );
                                values[468] = Some(
                                    TermAction::Reduce(StaticRules([3, 0], 1)),
                                );
                                values[469] = Some(
                                    TermAction::Reduce(StaticRules([3, 0], 1)),
                                );
                                values[470] = Some(
                                    TermAction::Reduce(StaticRules([3, 0], 1)),
                                );
                                values[473] = Some(
                                    TermAction::Reduce(StaticRules([3, 0], 1)),
                                );
                                values[478] = Some(
                                    TermAction::Reduce(StaticRules([3, 0], 1)),
                                );
                                values[481] = Some(
                                    TermAction::Reduce(StaticRules([2, 0], 1)),
                                );
                                values[482] = Some(
                                    TermAction::Reduce(StaticRules([2, 0], 1)),
                                );
                                values[483] = Some(
                                    TermAction::Reduce(StaticRules([2, 0], 1)),
                                );
                                values[486] = Some(
                                    TermAction::Reduce(StaticRules([2, 0], 1)),
                                );
                                values[491] = Some(
                                    TermAction::Reduce(StaticRules([2, 0], 1)),
                                );
                                values
                            },
                            spans: &[],
                            keys: &[],
                            ranks: None,
                        },
                        gotos: StaticRows {
                            values: &{
                                let mut values = [const { None }; 304usize];
                                values[9] = Some(ShiftTarget::new(25, true));
                                values[11] = Some(ShiftTarget::new(27, true));
                                values[12] = Some(ShiftTarget::new(33, true));
                                values[13] = Some(ShiftTarget::new(29, true));
                                values[14] = Some(ShiftTarget::new(31, true));
                                values[53] = Some(ShiftTarget::new(19, true));
                                values[54] = Some(ShiftTarget::new(17, true));
                                values[69] = Some(ShiftTarget::new(9, true));
                                values[70] = Some(ShiftTarget::new(17, true));
                                values[86] = Some(ShiftTarget::new(12, true));
                                values[110] = Some(ShiftTarget::new(14, true));
                                values[126] = Some(ShiftTarget::new(16, true));
                                values[166] = Some(ShiftTarget::new(21, true));
                                values[182] = Some(ShiftTarget::new(14, true));
                                values[190] = Some(ShiftTarget::new(24, true));
                                values[220] = Some(ShiftTarget::new(28, true));
                                values[221] = Some(ShiftTarget::new(29, true));
                                values[222] = Some(ShiftTarget::new(31, true));
                                values[272] = Some(ShiftTarget::new(25, true));
                                values[274] = Some(ShiftTarget::new(35, true));
                                values[276] = Some(ShiftTarget::new(37, true));
                                values[277] = Some(ShiftTarget::new(29, true));
                                values[278] = Some(ShiftTarget::new(31, true));
                                values[284] = Some(ShiftTarget::new(36, true));
                                values[285] = Some(ShiftTarget::new(29, true));
                                values[286] = Some(ShiftTarget::new(31, true));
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
        (5, 3, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (2, 3, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (5, 3, 0)
    }
}

// ==============================Generated Codes End===============================
        