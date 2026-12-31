
// ================================User Codes Begin================================
use crate::tokens::RepToken;

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 26
# of states: 65

0: Start -> tag_vtp item+
1: Start -> tag_utp item+
2: Start -> tag_uts item*
3: Start -> tag_unp Plain+
4: Start -> tag_uns Plain*
5: Start -> tag_usep $sep(Plain, comma, +)
6: Start -> tag_uact Counted+
7: Start -> tag_ntp WrapNt+
8: Start -> tag_sept $sep(item, comma, +)
9: Start -> tag_sepnt $sep(WrapNt, comma, *)
10: Start -> tag_opt OptEntry+
11: Start -> tag_chain LitChain+
12: Plain -> lparen item rparen
13: Counted -> lparen item rparen
14: WrapNt -> lparen item rparen
15: WrapNt -> num
16: OptEntry -> item opt_a? opt_b?
17: LitChain -> kw1 kw2 kw3 kw4 kw5 kw6
18: item+ -> item
19: item+ -> item+ item
20: item+ -> item+
21: item+ -> item
22: item+ -> item+ item
23: item* -> item+
24: item* ->
25: Plain+ -> Plain
26: Plain+ -> Plain+ Plain
27: Plain* -> Plain+
28: Plain* ->
29: $sep(Plain, comma, +) -> Plain
30: $sep(Plain, comma, +) -> $sep(Plain, comma, +) comma Plain
31: Counted+ -> Counted
32: Counted+ -> Counted+ Counted
33: WrapNt+ -> WrapNt
34: WrapNt+ -> WrapNt+ WrapNt
35: WrapNt+ -> WrapNt+
36: $sep(item, comma, +) -> item
37: $sep(item, comma, +) -> $sep(item, comma, +) comma item
38: $sep(item, comma, +) -> $sep(item, comma, +)
39: $sep(WrapNt, comma, +) -> WrapNt
40: $sep(WrapNt, comma, +) -> $sep(WrapNt, comma, +) comma WrapNt
41: $sep(WrapNt, comma, *) -> $sep(WrapNt, comma, +)
42: $sep(WrapNt, comma, *) ->
43: OptEntry+ -> OptEntry
44: OptEntry+ -> OptEntry+ OptEntry
45: OptEntry+ -> OptEntry+
46: LitChain+ -> LitChain
47: LitChain+ -> LitChain+ LitChain
48: LitChain+ -> LitChain+
49: opt_a? -> opt_a
50: opt_a? ->
51: opt_b? -> opt_b
52: opt_b? ->
53: Augmented -> VirtualStart(0) Start eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
/**Parse `Start` from an iterator of `RepToken` tokens.

`StartContext::new(data).parse(input)` returns the first successful `(value, userdata)` pair or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `u64`
- **User data** `u64`
- **Location** `::rusty_lr::DefaultLocation`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. If the user data implements `Default`, `default()` also works. `new_in(data, allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
#[allow(non_camel_case_types, dead_code)]
pub type StartContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = StartDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
///Depth-first context for [`StartContext`]. The allocator can be a borrowed handle.
pub type StartDfsContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    __Data<__RustyLRAllocator>,
    StartExtracter,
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

At a failing position, `term()` identifies the `RepToken` token or EOF. `location()` borrows the location of type `::rusty_lr::DefaultLocation`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr::DefaultReduceActionError`. Each entry in `branch_errors` owns user data of type `u64`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    RepToken,
    ::rusty_lr::DefaultLocation,
    ::rusty_lr::DefaultReduceActionError,
    u64,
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
    tag_vtp,
    tag_utp,
    tag_uts,
    tag_ntp,
    tag_unp,
    tag_uns,
    tag_usep,
    tag_uact,
    tag_sept,
    tag_sepnt,
    tag_opt,
    tag_chain,
    item,
    num,
    comma,
    lparen,
    rparen,
    opt_a,
    opt_b,
    kw1,
    kw2,
    kw3,
    kw4,
    kw5,
    kw6,
    __rustylr_other_terminals,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 29usize, "Terminal class index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::rusty_lr::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = RepToken;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::tag_vtp => "tag_vtp",
            TerminalClasses::tag_utp => "tag_utp",
            TerminalClasses::tag_uts => "tag_uts",
            TerminalClasses::tag_ntp => "tag_ntp",
            TerminalClasses::tag_unp => "tag_unp",
            TerminalClasses::tag_uns => "tag_uns",
            TerminalClasses::tag_usep => "tag_usep",
            TerminalClasses::tag_uact => "tag_uact",
            TerminalClasses::tag_sept => "tag_sept",
            TerminalClasses::tag_sepnt => "tag_sepnt",
            TerminalClasses::tag_opt => "tag_opt",
            TerminalClasses::tag_chain => "tag_chain",
            TerminalClasses::item => "item",
            TerminalClasses::num => "num",
            TerminalClasses::comma => "comma",
            TerminalClasses::lparen => "lparen",
            TerminalClasses::rparen => "rparen",
            TerminalClasses::opt_a => "opt_a",
            TerminalClasses::opt_b => "opt_b",
            TerminalClasses::kw1 => "kw1",
            TerminalClasses::kw2 => "kw2",
            TerminalClasses::kw3 => "kw3",
            TerminalClasses::kw4 => "kw4",
            TerminalClasses::kw5 => "kw5",
            TerminalClasses::kw6 => "kw6",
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
            RepToken::TagValuedTPlus => TerminalClasses::tag_vtp,
            RepToken::TagValuelessTPlus => TerminalClasses::tag_utp,
            RepToken::TagValuelessTStar => TerminalClasses::tag_uts,
            RepToken::TagValuedNtPlus => TerminalClasses::tag_ntp,
            RepToken::TagValuelessNtPlus => TerminalClasses::tag_unp,
            RepToken::TagValuelessNtStar => TerminalClasses::tag_uns,
            RepToken::TagValuelessSepNt => TerminalClasses::tag_usep,
            RepToken::TagValuelessNtAction => TerminalClasses::tag_uact,
            RepToken::TagSepT => TerminalClasses::tag_sept,
            RepToken::TagSepNt => TerminalClasses::tag_sepnt,
            RepToken::TagOpt => TerminalClasses::tag_opt,
            RepToken::TagLitChain => TerminalClasses::tag_chain,
            RepToken::Item(_) => TerminalClasses::item,
            RepToken::Num(_) => TerminalClasses::num,
            RepToken::Comma => TerminalClasses::comma,
            RepToken::LParen => TerminalClasses::lparen,
            RepToken::RParen => TerminalClasses::rparen,
            RepToken::OptA => TerminalClasses::opt_a,
            RepToken::OptB => TerminalClasses::opt_b,
            RepToken::Kw1 => TerminalClasses::kw1,
            RepToken::Kw2 => TerminalClasses::kw2,
            RepToken::Kw3 => TerminalClasses::kw3,
            RepToken::Kw4 => TerminalClasses::kw4,
            RepToken::Kw5 => TerminalClasses::kw5,
            RepToken::Kw6 => TerminalClasses::kw6,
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
    Start,
    Plain,
    Counted,
    WrapNt,
    OptEntry,
    LitChain,
    _itemPlusInner6,
    _itemPlus7,
    _itemPlus8,
    _itemStar9,
    _PlainPlus10,
    _PlainStar11,
    _PlainSepPlus12,
    _CountedPlus13,
    _WrapNtPlusInner14,
    _WrapNtPlus15,
    _itemSepPlusInner16,
    _itemSepPlus17,
    _WrapNtSepPlusInner18,
    _WrapNtSepStar19,
    _OptEntryPlusInner20,
    _OptEntryPlus21,
    _LitChainPlusInner22,
    _LitChainPlus23,
    _opt_aQuestion24,
    _opt_bQuestion25,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 27usize, "Non-terminal index out of bounds");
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
            NonTerminals::Start => "Start",
            NonTerminals::Plain => "Plain",
            NonTerminals::Counted => "Counted",
            NonTerminals::WrapNt => "WrapNt",
            NonTerminals::OptEntry => "OptEntry",
            NonTerminals::LitChain => "LitChain",
            NonTerminals::_itemPlusInner6 => "item+",
            NonTerminals::_itemPlus7 => "item+",
            NonTerminals::_itemPlus8 => "item+",
            NonTerminals::_itemStar9 => "item*",
            NonTerminals::_PlainPlus10 => "Plain+",
            NonTerminals::_PlainStar11 => "Plain*",
            NonTerminals::_PlainSepPlus12 => "$sep(Plain, comma, +)",
            NonTerminals::_CountedPlus13 => "Counted+",
            NonTerminals::_WrapNtPlusInner14 => "WrapNt+",
            NonTerminals::_WrapNtPlus15 => "WrapNt+",
            NonTerminals::_itemSepPlusInner16 => "$sep(item, comma, +)",
            NonTerminals::_itemSepPlus17 => "$sep(item, comma, +)",
            NonTerminals::_WrapNtSepPlusInner18 => "$sep(WrapNt, comma, +)",
            NonTerminals::_WrapNtSepStar19 => "$sep(WrapNt, comma, *)",
            NonTerminals::_OptEntryPlusInner20 => "OptEntry+",
            NonTerminals::_OptEntryPlus21 => "OptEntry+",
            NonTerminals::_LitChainPlusInner22 => "LitChain+",
            NonTerminals::_LitChainPlus23 => "LitChain+",
            NonTerminals::_opt_aQuestion24 => "opt_a?",
            NonTerminals::_opt_bQuestion25 => "opt_b?",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Start => None,
            NonTerminals::Plain => None,
            NonTerminals::Counted => None,
            NonTerminals::WrapNt => None,
            NonTerminals::OptEntry => None,
            NonTerminals::LitChain => None,
            NonTerminals::_itemPlusInner6 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_itemPlus7 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_itemPlus8 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_itemStar9 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_PlainPlus10 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_PlainStar11 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_PlainSepPlus12 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_CountedPlus13 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_WrapNtPlusInner14 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_WrapNtPlus15 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_itemSepPlusInner16 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_itemSepPlus17 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_WrapNtSepPlusInner18 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_WrapNtSepStar19 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_OptEntryPlusInner20 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_OptEntryPlus21 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_LitChainPlusInner22 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_LitChainPlus23 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_opt_aQuestion24 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_opt_bQuestion25 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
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
    RepToken,
    u64,
    Vec<RepToken, __RustyLRAllocator>,
    Option<RepToken>,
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
pub struct StartExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for StartExtracter {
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
    ) -> RepToken {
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
    ) -> Vec<RepToken, __RustyLRAllocator> {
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
    ) -> Option<RepToken> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant3(value) = slot else { unreachable!() };
        value
    }
    ///Start -> tag_vtp item+
    #[inline]
    fn reduce_Start_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut items = Self::__take__variant2::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                items
                    .into_iter()
                    .fold(
                        0u64,
                        |acc, tok| {
                            let RepToken::Item(v) = tok else { unreachable!() };
                            acc.wrapping_add(v as u64)
                        },
                    )
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_utp item+
    #[inline]
    fn reduce_Start_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
            Ok({ 1001 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_uts item*
    #[inline]
    fn reduce_Start_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
            Ok({ 1002 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_unp Plain+
    #[inline]
    fn reduce_Start_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
            Ok({ 1003 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_uns Plain*
    #[inline]
    fn reduce_Start_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
            Ok({ 1004 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_usep $sep(Plain, comma, +)
    #[inline]
    fn reduce_Start_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
            Ok({ 1005 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_uact Counted+
    #[inline]
    fn reduce_Start_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
            Ok({ *data })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_ntp WrapNt+
    #[inline]
    fn reduce_Start_7(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut items = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ items.wrapping_add(0u64) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_sept $sep(item, comma, +)
    #[inline]
    fn reduce_Start_8(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut items = Self::__take__variant2::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                items
                    .into_iter()
                    .fold(
                        0u64,
                        |acc, tok| {
                            let RepToken::Item(v) = tok else { unreachable!() };
                            acc.wrapping_add(v as u64)
                        },
                    )
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_sepnt $sep(WrapNt, comma, *)
    #[inline]
    fn reduce_Start_9(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut items = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ items.wrapping_add(0u64) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_opt OptEntry+
    #[inline]
    fn reduce_Start_10(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut items = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ items.wrapping_add(0u64) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Start -> tag_chain LitChain+
    #[inline]
    fn reduce_Start_11(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut chains = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ chains.wrapping_add(0u64) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Counted -> lparen item rparen
    #[inline]
    fn reduce_Counted_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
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
        __data_stack.truncate(__data_stack.len() - 2);
        (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                *data += 1;
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        Ok(())
    }
    ///WrapNt -> lparen item rparen
    #[inline]
    fn reduce_WrapNt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
        let mut it = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let RepToken::Item(v) = it else { unreachable!() };
                (v as u64).wrapping_add(1)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///WrapNt -> num
    #[inline]
    fn reduce_WrapNt_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
                let RepToken::Num(v) = n else { unreachable!() };
                v
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///OptEntry -> item opt_a? opt_b?
    #[inline]
    fn reduce_OptEntry_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant3::<false>(__data_stack);
        let mut a = Self::__take__variant3::<false>(__data_stack);
        let mut it = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let RepToken::Item(v) = it else { unreachable!() };
                (v as u64)
                    .wrapping_add(if a.is_some() { 10 } else { 0 })
                    .wrapping_add(if b.is_some() { 100 } else { 0 })
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///LitChain -> kw1 kw2 kw3 kw4 kw5 kw6
    #[inline]
    fn reduce_LitChain_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        __data_stack.truncate(__data_stack.len() - 5);
        debug_assert!(__push_data);
        let __res = (|| -> Result<_, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 6 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///WrapNt+ -> WrapNt+ WrapNt
    #[inline]
    fn reduce__WrapNtPlusInner14_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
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
    ///$sep(WrapNt, comma, +) -> $sep(WrapNt, comma, +) comma WrapNt
    #[inline]
    fn reduce__WrapNtSepPlusInner18_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(WrapNt, comma, *) ->
    #[inline]
    fn reduce__WrapNtSepStar19_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = 0u64;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///OptEntry+ -> OptEntry+ OptEntry
    #[inline]
    fn reduce__OptEntryPlusInner20_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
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
    ///LitChain+ -> LitChain+ LitChain
    #[inline]
    fn reduce__LitChainPlusInner22_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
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
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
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
    ///opt_a? ->
    #[inline]
    fn reduce__opt_aQuestion24_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///opt_b? ->
    #[inline]
    fn reduce__opt_bQuestion25_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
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
                Self::__variant3(__value) => {
                    Self::__variant3(
                        match __value {
                            Some(__item) => {
                                Some(
                                    (&::rusty_lr::parser::allocation::Leaf(__item))
                                        .copy_value()?,
                                )
                            }
                            None => None,
                        },
                    )
                }
                Self::Empty => Self::Empty,
                Self::__Allocator(never, _) => match *never {}
            },
        )
    }
    type Term = RepToken;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = u64;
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
        if !::core::mem::needs_drop::<Self::Term>()
            && matches!(
                current.as_ref(), Some((::rusty_lr::TerminalSymbol::Terminal(_), _,
                class)) if (matches!(state, 6usize | 8usize) && * class == 12usize)
            )
        {
            *consumed += 1;
            let Some((t, l, c)) = input.next() else { return Ok(()) };
            current = Some((::rusty_lr::TerminalSymbol::Terminal(t), l, c));
        }
        'tokens: while let Some((term, l, class)) = current {
            loop {
                state = match state {
                    1usize => {
                        match class {
                            0usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(2usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 2usize;
                                break;
                            }
                            1usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(5usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 5usize;
                                break;
                            }
                            2usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(7usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 7usize;
                                break;
                            }
                            3usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(10usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 10usize;
                                break;
                            }
                            4usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(18usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 18usize;
                                break;
                            }
                            5usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(24usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 24usize;
                                break;
                            }
                            6usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(27usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 27usize;
                                break;
                            }
                            7usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(32usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 32usize;
                                break;
                            }
                            8usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(38usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 38usize;
                                break;
                            }
                            9usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(42usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 42usize;
                                break;
                            }
                            10usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(48usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 48usize;
                                break;
                            }
                            11usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(56usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 56usize;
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
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(3usize))?;
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                Self::fold_init(values, 18u16 as usize)?;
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
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                {
                                    states.truncate(states.len() - 0u8 as usize);
                                    values.truncate(values.len() - 0u8 as usize);
                                    let __elem = t;
                                    match values.last_mut().unwrap() {
                                        Self::__variant2(__vec) => __vec.push_value(__elem)?,
                                        _ => unreachable!(),
                                    }
                                }
                                loop {
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 12usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        states.truncate(states.len() - 0u8 as usize);
                                        values.truncate(values.len() - 0u8 as usize);
                                        let __elem = t;
                                        match values.last_mut().unwrap() {
                                            Self::__variant2(__vec) => __vec.push_value(__elem)?,
                                            _ => unreachable!(),
                                        }
                                    }
                                }
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    5usize => {
                        match class {
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(6usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 6usize;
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
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                {
                                    states.truncate(states.len() - 0u8 as usize);
                                    values.truncate(values.len() - 0u8 as usize);
                                }
                                loop {
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 12usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        states.truncate(states.len() - 0u8 as usize);
                                        values.truncate(values.len() - 0u8 as usize);
                                    }
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 12usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        states.truncate(states.len() - 0u8 as usize);
                                        values.truncate(values.len() - 0u8 as usize);
                                    }
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 12usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        states.truncate(states.len() - 0u8 as usize);
                                        values.truncate(values.len() - 0u8 as usize);
                                    }
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 12usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        states.truncate(states.len() - 0u8 as usize);
                                        values.truncate(values.len() - 0u8 as usize);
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
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(8usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 8usize;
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
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                {
                                    states.truncate(states.len() - 0u8 as usize);
                                    values.truncate(values.len() - 0u8 as usize);
                                }
                                loop {
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 12usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        states.truncate(states.len() - 0u8 as usize);
                                        values.truncate(values.len() - 0u8 as usize);
                                    }
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 12usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        states.truncate(states.len() - 0u8 as usize);
                                        values.truncate(values.len() - 0u8 as usize);
                                    }
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 12usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        states.truncate(states.len() - 0u8 as usize);
                                        values.truncate(values.len() - 0u8 as usize);
                                    }
                                    {
                                        *consumed += 1;
                                        let Some((t, l, class)) = input.next() else {
                                            return Ok(())
                                        };
                                        if !matches!(class, 12usize) {
                                            current = Some((
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                class,
                                            ));
                                            continue 'tokens;
                                        }
                                        states.truncate(states.len() - 0u8 as usize);
                                        values.truncate(values.len() - 0u8 as usize);
                                    }
                                }
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    10usize => {
                        match class {
                            13usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(11usize))?;
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                state = 11usize;
                                break;
                            }
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(12usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 12usize;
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
                            13usize | 14usize | 15usize => {
                                let depth = states.len() - 1usize;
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
                    12usize => {
                        match (*offset as usize, class) {
                            (0, 12usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    states.push_value(I::from_usize_unchecked(12usize))?;
                                    values
                                        .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 16usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    states.push_value(I::from_usize_unchecked(13usize))?;
                                    values.push_value(Self::new_empty())?;
                                    *offset = 0u16;
                                }
                                state = 13usize;
                                break;
                            }
                            (1usize, 16usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(13usize))?;
                                state = 13usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    13usize => {
                        match class {
                            13usize | 14usize | 15usize => {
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
                    14usize => {
                        match class {
                            13usize | 15usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32783usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    33usize,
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
                            13usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(11usize))?;
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                state = 11usize;
                                break;
                            }
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(12usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 12usize;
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
                            13usize | 15usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32783usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    34usize,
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
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(19usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 19usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    19usize => {
                        match (*offset as usize, class) {
                            (0, 12usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    states.push_value(I::from_usize_unchecked(19usize))?;
                                    values.push_value(Self::new_empty())?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 16usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    states.push_value(I::from_usize_unchecked(20usize))?;
                                    values.push_value(Self::new_empty())?;
                                    *offset = 0u16;
                                }
                                state = 20usize;
                                break;
                            }
                            (1usize, 16usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(20usize))?;
                                state = 20usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    20usize => {
                        match class {
                            14usize | 15usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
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
                                    12usize,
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
                            15usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 18usize {
                                    32790usize
                                } else {
                                    32793usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    25usize,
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
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(19usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 19usize;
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
                            15usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 18usize {
                                    32790usize
                                } else {
                                    32793usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    26usize,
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
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(19usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 19usize;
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
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(19usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 19usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    27usize => {
                        match class {
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(19usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 19usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    28usize => {
                        match class {
                            14usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32797usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    29usize,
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
                                states.push_value(I::from_usize_unchecked(30usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 30usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    29usize => {
                        match class {
                            14usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(30usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 30usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    30usize => {
                        match class {
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(19usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 19usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    31usize => {
                        match class {
                            14usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32797usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    30usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states[depth + 1] = I::from_usize_unchecked(30usize);
                                states.truncate(depth + 2);
                                values.push_value(Self::new_empty())?;
                                state = 30usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    32usize => {
                        match class {
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(33usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 33usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    33usize => {
                        match (*offset as usize, class) {
                            (0, 12usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    states.push_value(I::from_usize_unchecked(33usize))?;
                                    values.push_value(Self::new_empty())?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 16usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    states.push_value(I::from_usize_unchecked(34usize))?;
                                    values.push_value(Self::new_empty())?;
                                    *offset = 0u16;
                                }
                                state = 34usize;
                                break;
                            }
                            (1usize, 16usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(34usize))?;
                                state = 34usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    34usize => {
                        match class {
                            15usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 32usize {
                                    32803usize
                                } else {
                                    32805usize
                                });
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
                    35usize => {
                        match class {
                            15usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32804usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    31usize,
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
                                states.push_value(I::from_usize_unchecked(33usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 33usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    36usize => {
                        match class {
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(33usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 33usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    37usize => {
                        match class {
                            15usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32804usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    32usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states[depth + 1] = I::from_usize_unchecked(33usize);
                                states.truncate(depth + 2);
                                values.push_value(Self::new_empty())?;
                                state = 33usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    38usize => {
                        match class {
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(39usize))?;
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                Self::fold_init(values, 36u16 as usize)?;
                                state = 39usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    39usize => {
                        match class {
                            14usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(40usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 40usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    40usize => {
                        match class {
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                {
                                    states.truncate(states.len() - 1u8 as usize);
                                    values.truncate(values.len() - 1u8 as usize);
                                    let __elem = t;
                                    match values.last_mut().unwrap() {
                                        Self::__variant2(__vec) => __vec.push_value(__elem)?,
                                        _ => unreachable!(),
                                    }
                                }
                                state = 39usize;
                                loop {
                                    *consumed += 1;
                                    let Some((sep, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if !matches!(class, 14usize) {
                                        current = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(sep),
                                            l,
                                            class,
                                        ));
                                        continue 'tokens;
                                    }
                                    *consumed += 1;
                                    let next = input.next();
                                    if !matches!(next, Some((_, _, 12usize))) {
                                        states.push_value(I::from_usize_unchecked(40usize))?;
                                        values.push_value(Self::new_empty())?;
                                        state = 40usize;
                                        current = next
                                            .map(|(t, l, c)| (
                                                ::rusty_lr::TerminalSymbol::Terminal(t),
                                                l,
                                                c,
                                            ));
                                        continue 'tokens;
                                    }
                                    let (t, _, _) = next.unwrap();
                                    let __elem = t;
                                    match values.last_mut().unwrap() {
                                        Self::__variant2(__vec) => __vec.push_value(__elem)?,
                                        _ => unreachable!(),
                                    }
                                }
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    42usize => {
                        match class {
                            13usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(11usize))?;
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                state = 11usize;
                                break;
                            }
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(12usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 12usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    43usize => {
                        match class {
                            14usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32812usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    39usize,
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
                                states.push_value(I::from_usize_unchecked(45usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 45usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    44usize => {
                        match class {
                            14usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(45usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 45usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    45usize => {
                        match class {
                            13usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(11usize))?;
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                state = 11usize;
                                break;
                            }
                            15usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(12usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 12usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    46usize => {
                        match class {
                            14usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32812usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    40usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states[depth + 1] = I::from_usize_unchecked(45usize);
                                states.truncate(depth + 2);
                                values.push_value(Self::new_empty())?;
                                state = 45usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    48usize => {
                        match class {
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                state = 49usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    49usize => {
                        match class {
                            17usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(50usize))?;
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                Self::fold_init(values, 49u16 as usize)?;
                                state = 50usize;
                                break;
                            }
                            12usize | 18usize => {
                                let depth = states.len() - 0usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32818usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    50usize,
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
                    50usize => {
                        match class {
                            18usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(51usize))?;
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                Self::fold_init(values, 51u16 as usize)?;
                                state = 51usize;
                                break;
                            }
                            12usize => {
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    32819usize & 0x8000 != 0,
                                    52usize,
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
                                let cell = (if base == 48usize {
                                    32820usize
                                } else {
                                    32822usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    16usize,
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
                    51usize => {
                        match class {
                            12usize => {
                                let depth = states.len() - 3usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 48usize {
                                    32820usize
                                } else {
                                    32822usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    16usize,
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
                    52usize => {
                        match class {
                            12usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32821usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    43usize,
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
                    53usize => {
                        match class {
                            12usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(49usize))?;
                                values
                                    .push_value(Self::new_terminal(t, *values.allocator())?)?;
                                state = 49usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    54usize => {
                        match class {
                            12usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32821usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    44usize,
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
                    56usize => {
                        match class {
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(57usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 57usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    57usize => {
                        match (*offset as usize, class) {
                            (0, 20usize) => {
                                {
                                    let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                        unreachable!()
                                    };
                                    states.push_value(I::from_usize_unchecked(57usize))?;
                                    values.push_value(Self::new_empty())?;
                                    *offset = 1u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 21usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    states.push_value(I::from_usize_unchecked(57usize))?;
                                    values.push_value(Self::new_empty())?;
                                    *offset = 2u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 22usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    states.push_value(I::from_usize_unchecked(57usize))?;
                                    values.push_value(Self::new_empty())?;
                                    *offset = 3u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 23usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    states.push_value(I::from_usize_unchecked(57usize))?;
                                    values.push_value(Self::new_empty())?;
                                    *offset = 4u16;
                                }
                                *consumed += 1;
                                {
                                    let Some((t, l, class)) = input.next() else {
                                        return Ok(())
                                    };
                                    if class != 24usize {
                                        *look = Some((
                                            ::rusty_lr::TerminalSymbol::Terminal(t),
                                            l,
                                            class,
                                        ));
                                        return Ok(());
                                    }
                                    states.push_value(I::from_usize_unchecked(58usize))?;
                                    values.push_value(Self::new_empty())?;
                                    *offset = 0u16;
                                }
                                state = 58usize;
                                break;
                            }
                            (1usize, 21usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 2u16;
                                states.push_value(I::from_usize_unchecked(57usize))?;
                                state = 57usize;
                                break;
                            }
                            (2usize, 22usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 3u16;
                                states.push_value(I::from_usize_unchecked(57usize))?;
                                state = 57usize;
                                break;
                            }
                            (3usize, 23usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 4u16;
                                states.push_value(I::from_usize_unchecked(57usize))?;
                                state = 57usize;
                                break;
                            }
                            (4usize, 24usize) => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                values.push_value(Self::new_empty())?;
                                *offset = 0u16;
                                states.push_value(I::from_usize_unchecked(58usize))?;
                                state = 58usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    58usize => {
                        match class {
                            19usize => {
                                let depth = states.len() - 6usize;
                                let base = states[depth - 1].into_usize();
                                let cell = (if base == 56usize {
                                    32827usize
                                } else {
                                    32829usize
                                });
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    17usize,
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
                    59usize => {
                        match class {
                            19usize => {
                                let depth = states.len() - 1usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32828usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    46usize,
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
                                states.push_value(I::from_usize_unchecked(57usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 57usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    60usize => {
                        match class {
                            19usize => {
                                let ::rusty_lr::TerminalSymbol::Terminal(t) = term else {
                                    unreachable!()
                                };
                                states.push_value(I::from_usize_unchecked(57usize))?;
                                values.push_value(Self::new_empty())?;
                                state = 57usize;
                                break;
                            }
                            _ => {
                                *look = Some((term, l, class));
                                return Ok(());
                            }
                        }
                    }
                    61usize => {
                        match class {
                            19usize => {
                                let depth = states.len() - 2usize;
                                let base = states[depth - 1].into_usize();
                                let cell = 32828usize;
                                let mut reduced = <Self::Location as ::rusty_lr::Location>::new(
                                    ::core::iter::empty(),
                                    0,
                                );
                                if let Err(e) = Self::reduce_action(
                                    values,
                                    loc,
                                    cell & 0x8000 != 0,
                                    47usize,
                                    &term,
                                    user,
                                    &mut reduced,
                                ) {
                                    *look = Some((term, l, class));
                                    return Err(e.at(base));
                                }
                                let dest = cell & 0x7fff;
                                states[depth] = I::from_usize_unchecked(dest);
                                states[depth + 1] = I::from_usize_unchecked(57usize);
                                states.truncate(depth + 2);
                                values.push_value(Self::new_empty())?;
                                state = 57usize;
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
                Self::reduce_Start_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            1usize => {
                Self::reduce_Start_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_Start_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::reduce_Start_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_Start_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_Start_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_Start_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_Start_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            8usize => {
                Self::reduce_Start_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            9usize => {
                Self::reduce_Start_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            10usize => {
                Self::reduce_Start_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce_Start_11(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce_Counted_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce_WrapNt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            15usize => {
                Self::reduce_WrapNt_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            16usize => {
                Self::reduce_OptEntry_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            17usize => {
                Self::reduce_LitChain_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            34usize => {
                Self::reduce__WrapNtPlusInner14_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            40usize => {
                Self::reduce__WrapNtSepPlusInner18_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            42usize => {
                Self::reduce__WrapNtSepStar19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            44usize => {
                Self::reduce__OptEntryPlusInner20_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            47usize => {
                Self::reduce__LitChainPlusInner22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            50usize => {
                Self::reduce__opt_aQuestion24_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce__opt_bQuestion25_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            20usize | 33usize | 35usize | 38usize | 39usize | 41usize | 43usize | 45usize
            | 46usize | 48usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            24usize | 28usize => {
                data_stack.push_value(Self::Empty)?;
                Ok(())
            }
            23usize | 25usize | 27usize | 29usize | 31usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            26usize | 32usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                let new_len = data_stack.len() - 2usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            12usize | 30usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 3usize);
                }
                let new_len = data_stack.len() - 3usize;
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
            25usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108889u32),
            26usize => ::rusty_lr::parser::table::FoldAction::from_packed(50331674u32),
            29usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108893u32),
            30usize => ::rusty_lr::parser::table::FoldAction::from_packed(50397214u32),
            31usize => ::rusty_lr::parser::table::FoldAction::from_packed(67108895u32),
            32usize => ::rusty_lr::parser::table::FoldAction::from_packed(50331680u32),
            33usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777249u32),
            34usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554466u32),
            39usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777255u32),
            40usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620008u32),
            43usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777259u32),
            44usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554476u32),
            46usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777262u32),
            47usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554479u32),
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
            18usize => {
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
                *slot = Self::__variant2(__res);
            }
            33usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            36usize => {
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
                *slot = Self::__variant2(__res);
            }
            39usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            43usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            46usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| acc.wrapping_add(v);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            49usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                *slot = Self::__variant3(__res);
            }
            51usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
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
            19usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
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
            34usize => {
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
                                acc.wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            37usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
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
            40usize => {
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
                                acc.wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            44usize => {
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
                                acc.wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            47usize => {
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
                                acc.wrapping_add(v)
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
    Parser, __Data < __RustyLRAllocator >, (RepToken, "RepToken", false, &
    ["%tokentype"]), (u64, "u64", false, & ["$sep(WrapNt, comma, *)",
    "$sep(WrapNt, comma, +)", "LitChain", "LitChain+", "OptEntry", "OptEntry+", "Start",
    "WrapNt", "WrapNt+"]), (Vec < RepToken, __RustyLRAllocator >,
    "Vec<RepToken, $allocator>", false, & ["$sep(item, comma, +)", "item+"]), (Option <
    RepToken >, "Option<RepToken>", false, & ["opt_a?", "opt_b?"])
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u8,
    ::rusty_lr::parser::table::PackedActions<u8, 29usize, 27usize>,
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
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 2, 3, 3, 4, 5, 6, 6, 7, 8, 8, 9, 9,
            10, 10, 11, 11, 12, 12, 13, 13, 14, 14, 15, 16, 16, 17, 18, 18, 19, 19, 20,
            20, 21, 22, 22, 23, 24, 24, 25, 25, 26,
        ],
        rule_lengths: &[
            2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 1, 3, 6, 1, 2, 1, 1, 2, 1, 0, 1,
            2, 1, 0, 1, 3, 1, 2, 1, 2, 1, 1, 3, 1, 1, 3, 1, 0, 1, 2, 1, 1, 2, 1, 1, 0, 1,
            0, 3,
        ],
        shift_term_data: &[
            2147516444, 65536, 163841, 229378, 327683, 589828, 786437, 884742, 1048583,
            1245192, 1376265, 1572874, 1835019, 2147581964, 2147581964, 196620, 196620,
            262156, 262156, 2147844109, 393231, 2147844109, 393231, 622607, 622607,
            622607, 622607, 622607, 983054, 622607, 1081359, 1081359, 2148761612,
            1310734, 2148761612, 2147844109, 393231, 1474574, 2147844109, 393231,
            2149089292, 2149122065, 2149154834, 2149089292, 1867795, 1867795, 2149580827,
        ],
        shift_term_offsets: &[
            0, 1, 13, 14, 15, 15, 16, 17, 18, 19, 19, 21, 21, 21, 21, 21, 23, 23, 23, 24,
            24, 24, 24, 25, 25, 26, 27, 27, 28, 28, 29, 30, 30, 31, 31, 31, 31, 32, 32,
            33, 34, 35, 35, 37, 37, 38, 40, 40, 40, 41, 42, 43, 43, 43, 44, 44, 44, 45,
            45, 45, 45, 46, 46, 46, 47, 47,
        ],
        shift_term_folds: &[
            13, 16777234, 14, 33554451, 15, 67108885, 16, 50331670, 17, 67108885, 18,
            50331670, 32, 16777252, 34, 33620005, 41, 16777265, 42, 16777267,
        ],
        shift_nonterm_data: &[
            2149548032, 2147581958, 2147614727, 2147680264, 2147745800, 2147778569,
            2147942403, 2147975182, 2148040719, 2148007939, 2148171777, 2148204554,
            2148237313, 2148171777, 2148302858, 2148335627, 2148237313, 2148401153,
            2148433932, 2148499457, 2148630530, 2148663309, 2148696066, 2148761616,
            2148827153, 2148892675, 2148925458, 2149023763, 2148990979, 2149187588,
            2149220372, 2149285909, 2149122072, 2149154841, 2149253124, 2149416965,
            2149449750, 2149515287, 2149482501,
        ],
        shift_nonterm_offsets: &[
            0, 0, 1, 3, 3, 3, 4, 4, 6, 6, 6, 9, 9, 9, 9, 9, 10, 10, 10, 12, 12, 12, 12,
            13, 13, 16, 17, 17, 19, 19, 19, 20, 20, 22, 22, 22, 22, 23, 23, 25, 25, 25,
            25, 28, 28, 28, 29, 29, 29, 32, 33, 34, 34, 34, 35, 35, 35, 38, 38, 38, 38,
            39, 39, 39, 39, 39,
        ],
        reduce_data: &[
            27, 1, 20, 27, 1, 0, 27, 1, 1, 27, 1, 24, 27, 1, 23, 27, 1, 2, 13, 1, 15, 14,
            1, 15, 15, 1, 15, 27, 1, 15, 13, 1, 14, 14, 1, 14, 15, 1, 14, 27, 1, 14, 13,
            1, 33, 15, 1, 33, 27, 1, 33, 27, 1, 35, 13, 1, 34, 15, 1, 34, 27, 1, 34, 27,
            1, 7, 14, 1, 12, 15, 1, 12, 27, 1, 12, 15, 1, 25, 27, 1, 25, 27, 1, 3, 15, 1,
            26, 27, 1, 26, 27, 1, 28, 27, 1, 27, 27, 1, 4, 14, 1, 29, 27, 1, 29, 27, 1,
            5, 14, 1, 30, 27, 1, 30, 15, 1, 13, 27, 1, 13, 15, 1, 31, 27, 1, 31, 27, 1,
            6, 15, 1, 32, 27, 1, 32, 27, 1, 38, 27, 1, 8, 27, 1, 42, 14, 1, 39, 27, 1,
            39, 27, 1, 41, 14, 1, 40, 27, 1, 40, 27, 1, 9, 12, 1, 50, 18, 1, 50, 27, 1,
            50, 12, 1, 52, 27, 1, 52, 12, 1, 16, 27, 1, 16, 12, 1, 43, 27, 1, 43, 27, 1,
            45, 12, 1, 44, 27, 1, 44, 27, 1, 10, 19, 1, 17, 27, 1, 17, 19, 1, 46, 27, 1,
            46, 27, 1, 48, 19, 1, 47, 27, 1, 47, 27, 1, 11,
        ],
        reduce_offsets: &[
            0, 0, 0, 0, 3, 6, 6, 9, 12, 15, 18, 18, 30, 30, 42, 51, 54, 63, 66, 66, 66,
            75, 81, 84, 90, 93, 96, 99, 99, 105, 108, 108, 114, 114, 114, 120, 126, 129,
            135, 135, 138, 138, 141, 144, 150, 153, 153, 159, 162, 162, 171, 177, 183,
            189, 192, 198, 201, 201, 201, 207, 213, 216, 222, 225, 225, 225,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = RepToken;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u8;
    type ReduceRules = u8;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CONFLICTS: bool = false;
    const HAS_CHAINS: bool = true;
    const HAS_TERMINAL_FOLDS: bool = true;
    #[inline(always)]
    fn default_reduction(state: usize, class: Self::TermClass) -> Option<usize> {
        static MASKS: [u64; 65usize] = [
            0u64, 0u64, 0u64, 0u64, 134217728u64, 0u64, 0u64, 0u64, 0u64, 134217728u64,
            0u64, 134275072u64, 0u64, 134275072u64, 134258688u64, 0u64, 134258688u64,
            134217728u64, 0u64, 0u64, 134266880u64, 134250496u64, 0u64, 134250496u64,
            0u64, 0u64, 134217728u64, 0u64, 134234112u64, 0u64, 0u64, 134234112u64, 0u64,
            0u64, 134250496u64, 134250496u64, 0u64, 134250496u64, 0u64, 0u64, 0u64,
            134217728u64, 0u64, 134234112u64, 0u64, 0u64, 134234112u64, 134217728u64,
            0u64, 0u64, 0u64, 134221824u64, 134221824u64, 0u64, 134221824u64,
            134217728u64, 0u64, 0u64, 134742016u64, 134742016u64, 0u64, 134742016u64,
            134217728u64, 0u64, 0u64,
        ];
        static RULES: [u16; 65usize] = [
            0u16, 0u16, 0u16, 0u16, 1u16, 0u16, 0u16, 0u16, 0u16, 3u16, 0u16, 16u16,
            0u16, 15u16, 34u16, 0u16, 35u16, 8u16, 0u16, 0u16, 13u16, 26u16, 0u16, 27u16,
            0u16, 0u16, 5u16, 0u16, 30u16, 0u16, 0u16, 31u16, 0u16, 0u16, 14u16, 32u16,
            0u16, 33u16, 0u16, 0u16, 0u16, 9u16, 0u16, 40u16, 0u16, 0u16, 41u16, 10u16,
            0u16, 0u16, 0u16, 17u16, 44u16, 0u16, 45u16, 11u16, 0u16, 0u16, 18u16, 47u16,
            0u16, 48u16, 12u16, 0u16, 0u16,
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
        static ACTIONS: [u32; 1885usize] = Parser::__ROWS.actions::<1885usize>(29usize);
        static GOTOS: [u16; 1755usize] = Parser::__ROWS.gotos::<1755usize>(27usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 29usize,
            goto_width: 27usize,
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
            }; 54usize];
            let mut i = 0;
            while i < 54usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 65usize];
            states[64usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[12, 13, 2, 19, 20, 2, 33, 34, 2, 57, 58, 5];
            const STEPS: &[u16] = &[32780, 16, 12, 16, 12, 16, 20, 21, 22, 23, 24];
            let mut steps = [ChainStep {
                expected: TerminalClasses::from_usize(0),
                target: ShiftTarget::new(0, false),
                next_offset: 0,
            }; 11usize];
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
                        let mut ids = [0; 54usize];
                        let mut i = 0;
                        while i < 54usize {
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
        