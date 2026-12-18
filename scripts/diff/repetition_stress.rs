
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
///Alias of [`StartDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type StartContext = StartDfsContext;
#[allow(non_camel_case_types, dead_code)]
pub type StartDfsContext = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    Data,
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
pub type Tables = ::rusty_lr::parser::table::DenseFlatTables<
    TerminalClasses,
    NonTerminals,
    u8,
    u8,
>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr::parser::nondeterministic::ParseError<
    RepToken,
    ::rusty_lr::DefaultLocation,
    ::rusty_lr::DefaultReduceActionError,
    u64,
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
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 29usize, "Terminal class index {} is out of bounds (max {})", value,
            29usize
        );
        unsafe { ::std::mem::transmute(value as usize) }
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
            TerminalClasses::__rustylr_other_terminals => "__rustylr_other_terminals",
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
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 27usize, "Non-terminal index {} is out of bounds (max {})", value,
            27usize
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
    __RustyLRData0,
    __RustyLRData1,
    __RustyLRData2,
    __RustyLRData3,
    __RustyLRData4,
> {
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    __variant2(__RustyLRData2),
    __variant3(__RustyLRData3),
    __variant4(__RustyLRData4),
    Empty,
}
pub type Data = __RustyLRData<RepToken, u64, Vec<RepToken>, Vec<u64>, Option<RepToken>>;
impl ::std::fmt::Debug for Data {
    fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
        match self {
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
pub struct StartExtracter;
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data> for StartExtracter {
    type StartType = u64;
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
    ///Start -> tag_vtp item+
    #[inline]
    fn reduce_Start_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            items
                .into_iter()
                .fold(
                    0u64,
                    |acc, tok| {
                        let RepToken::Item(v) = tok else { unreachable!() };
                        acc.wrapping_add(v as u64)
                    },
                )
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_utp item+
    #[inline]
    fn reduce_Start_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 1001 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_uts item*
    #[inline]
    fn reduce_Start_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 1002 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_unp Plain+
    #[inline]
    fn reduce_Start_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 1003 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_uns Plain*
    #[inline]
    fn reduce_Start_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 1004 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_usep $sep(Plain, comma, +)
    #[inline]
    fn reduce_Start_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 1005 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_uact Counted+
    #[inline]
    fn reduce_Start_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { *data };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_ntp WrapNt+
    #[inline]
    fn reduce_Start_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { items.into_iter().fold(0u64, |acc, v| acc.wrapping_add(v)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_sept $sep(item, comma, +)
    #[inline]
    fn reduce_Start_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            items
                .into_iter()
                .fold(
                    0u64,
                    |acc, tok| {
                        let RepToken::Item(v) = tok else { unreachable!() };
                        acc.wrapping_add(v as u64)
                    },
                )
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_sepnt $sep(WrapNt, comma, *)
    #[inline]
    fn reduce_Start_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { items.into_iter().fold(0u64, |acc, v| acc.wrapping_add(v)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_opt OptEntry+
    #[inline]
    fn reduce_Start_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { items.into_iter().fold(0u64, |acc, v| acc.wrapping_add(v)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Start -> tag_chain LitChain+
    #[inline]
    fn reduce_Start_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut chains = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { chains.into_iter().fold(0u64, |acc, v| acc.wrapping_add(v)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Counted -> lparen item rparen
    #[inline]
    fn reduce_Counted_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        {
            *data += 1;
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///WrapNt -> lparen item rparen
    #[inline]
    fn reduce_WrapNt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut it = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let RepToken::Item(v) = it else { unreachable!() };
            (v as u64).wrapping_add(1)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WrapNt -> num
    #[inline]
    fn reduce_WrapNt_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        let mut n = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let RepToken::Num(v) = n else { unreachable!() };
            v
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OptEntry -> item opt_a? opt_b?
    #[inline]
    fn reduce_OptEntry_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut it = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let RepToken::Item(v) = it else { unreachable!() };
            (v as u64)
                .wrapping_add(if a.is_some() { 10 } else { 0 })
                .wrapping_add(if b.is_some() { 100 } else { 0 })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LitChain -> kw1 kw2 kw3 kw4 kw5 kw6
    #[inline]
    fn reduce_LitChain_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        __data_stack.truncate(__data_stack.len() - 6);
        let __res = { 6 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///item+ -> item+
    #[inline]
    fn reduce__itemPlus7_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WrapNt+ -> WrapNt
    #[inline]
    fn reduce__WrapNtPlusInner14_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WrapNt+ -> WrapNt+ WrapNt
    #[inline]
    fn reduce__WrapNtPlusInner14_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant3(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///WrapNt+ -> WrapNt+
    #[inline]
    fn reduce__WrapNtPlus15_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(item, comma, +) -> $sep(item, comma, +)
    #[inline]
    fn reduce__itemSepPlus17_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(WrapNt, comma, +) -> WrapNt
    #[inline]
    fn reduce__WrapNtSepPlusInner18_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(WrapNt, comma, +) -> $sep(WrapNt, comma, +) comma WrapNt
    #[inline]
    fn reduce__WrapNtSepPlusInner18_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant3(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(WrapNt, comma, *) -> $sep(WrapNt, comma, +)
    #[inline]
    fn reduce__WrapNtSepStar19_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(WrapNt, comma, *) ->
    #[inline]
    fn reduce__WrapNtSepStar19_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OptEntry+ -> OptEntry
    #[inline]
    fn reduce__OptEntryPlusInner20_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OptEntry+ -> OptEntry+ OptEntry
    #[inline]
    fn reduce__OptEntryPlusInner20_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant3(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///OptEntry+ -> OptEntry+
    #[inline]
    fn reduce__OptEntryPlus21_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LitChain+ -> LitChain
    #[inline]
    fn reduce__LitChainPlusInner22_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LitChain+ -> LitChain+ LitChain
    #[inline]
    fn reduce__LitChainPlusInner22_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant3(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///LitChain+ -> LitChain+
    #[inline]
    fn reduce__LitChainPlus23_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///opt_a? ->
    #[inline]
    fn reduce__opt_aQuestion24_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///opt_b? ->
    #[inline]
    fn reduce__opt_bQuestion25_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<RepToken>,
        data: &mut u64,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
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
impl ::rusty_lr::parser::semantic_value::SemanticValue for Data {
    type Term = RepToken;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = u64;
    type Location = ::rusty_lr::DefaultLocation;
    const ELIDE_NOOP_LOCATION_STACK: bool = <::rusty_lr::DefaultLocation as ::rusty_lr::Location>::IS_NOOP;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(term: Self::Term) -> Self {
        Self::__terminals(term)
    }
    fn reduce_action(
        data_stack: &mut Vec<Self>,
        location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        push_data: bool,
        rule_index: usize,
        lookahead: &::rusty_lr::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), Self::ReduceActionError> {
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
            20usize => {
                Self::reduce__itemPlus7_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            33usize => {
                Self::reduce__WrapNtPlusInner14_0(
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
            35usize => {
                Self::reduce__WrapNtPlus15_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            38usize => {
                Self::reduce__itemSepPlus17_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            39usize => {
                Self::reduce__WrapNtSepPlusInner18_0(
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
            41usize => {
                Self::reduce__WrapNtSepStar19_0(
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
            43usize => {
                Self::reduce__OptEntryPlusInner20_0(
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
            45usize => {
                Self::reduce__OptEntryPlus21_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            46usize => {
                Self::reduce__LitChainPlusInner22_0(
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
            48usize => {
                Self::reduce__LitChainPlus23_0(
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
            24usize | 28usize => {
                data_stack.push(Self::Empty);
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
                data_stack[new_len] = Self::Empty;
                Ok(())
            }
            12usize | 30usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 3usize);
                }
                let new_len = data_stack.len() - 3usize;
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
    fn fold_init(data_stack: &mut Vec<Self>, rule_index: usize) {
        match rule_index {
            18usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            33usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant3(__res));
            }
            36usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            39usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant3(__res));
            }
            43usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant3(__res));
            }
            46usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant3(__res));
            }
            49usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            51usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            _ => unreachable!("Invalid fold_init rule: {}", rule_index),
        }
    }
    #[inline]
    fn fold_append(data_stack: &mut Vec<Self>, rule_index: usize, pop_extra: usize) {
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant3(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant3(__vec) => __vec.push(__elem),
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
                    Self::__variant3(__vec) => __vec.push(__elem),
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
                    Self::__variant3(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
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
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                static RULE_NAMES: &[u32] = &[
                    0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 2, 3, 3, 4, 5, 6, 6, 7, 8, 8,
                    9, 9, 10, 10, 11, 11, 12, 12, 13, 13, 14, 14, 15, 16, 16, 17, 18, 18,
                    19, 19, 20, 20, 21, 22, 22, 23, 24, 24, 25, 25, 26,
                ];
                static RULE_LENGTHS: &[u32] = &[
                    2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 1, 3, 6, 1, 2, 1, 1, 2,
                    1, 0, 1, 2, 1, 0, 1, 3, 1, 2, 1, 2, 1, 1, 3, 1, 1, 3, 1, 0, 1, 2, 1,
                    1, 2, 1, 1, 0, 1, 0, 3,
                ];
                static SHIFT_TERM_DATA: &[u32] = &[
                    2147516444, 65536, 163841, 229378, 327683, 589828, 786437, 884742,
                    1048583, 1245192, 1376265, 1572874, 1835019, 2147581964, 2147581964,
                    196620, 196620, 262156, 262156, 2147844109, 393231, 2147844109,
                    393231, 622607, 622607, 622607, 622607, 622607, 983054, 622607,
                    1081359, 1081359, 2148761612, 1310734, 2148761612, 2147844109,
                    393231, 1474574, 2147844109, 393231, 2149089292, 2149122065,
                    2149154834, 2149089292, 1867795, 1867795, 2149580827,
                ];
                static SHIFT_TERM_OFFSETS: &[u32] = &[
                    0, 1, 13, 14, 15, 15, 16, 17, 18, 19, 19, 21, 21, 21, 21, 21, 23, 23,
                    23, 24, 24, 24, 24, 25, 25, 26, 27, 27, 28, 28, 29, 30, 30, 31, 31,
                    31, 31, 32, 32, 33, 34, 35, 35, 37, 37, 38, 40, 40, 40, 41, 42, 43,
                    43, 43, 44, 44, 44, 45, 45, 45, 45, 46, 46, 46, 47, 47,
                ];
                static SHIFT_NONTERM_DATA: &[u32] = &[
                    2149548032, 2147581958, 2147614727, 2147680264, 2147745800,
                    2147778569, 2147942403, 2147975182, 2148040719, 2148007939,
                    2148171777, 2148204554, 2148237313, 2148171777, 2148302858,
                    2148335627, 2148237313, 2148401153, 2148433932, 2148499457,
                    2148630530, 2148663309, 2148696066, 2148761616, 2148827153,
                    2148892675, 2148925458, 2149023763, 2148990979, 2149187588,
                    2149220372, 2149285909, 2149122072, 2149154841, 2149253124,
                    2149416965, 2149449750, 2149515287, 2149482501,
                ];
                static SHIFT_NONTERM_OFFSETS: &[u32] = &[
                    0, 0, 1, 3, 3, 3, 4, 4, 6, 6, 6, 9, 9, 9, 9, 9, 10, 10, 10, 12, 12,
                    12, 12, 13, 13, 16, 17, 17, 19, 19, 19, 20, 20, 22, 22, 22, 22, 23,
                    23, 25, 25, 25, 25, 28, 28, 28, 29, 29, 29, 32, 33, 34, 34, 34, 35,
                    35, 35, 38, 38, 38, 38, 39, 39, 39, 39, 39,
                ];
                static REDUCE_DATA: &[u32] = &[
                    27, 1, 20, 27, 1, 0, 27, 1, 1, 27, 1, 24, 27, 1, 23, 27, 1, 2, 13, 1,
                    15, 14, 1, 15, 15, 1, 15, 27, 1, 15, 13, 1, 14, 14, 1, 14, 15, 1, 14,
                    27, 1, 14, 13, 1, 33, 15, 1, 33, 27, 1, 33, 27, 1, 35, 13, 1, 34, 15,
                    1, 34, 27, 1, 34, 27, 1, 7, 14, 1, 12, 15, 1, 12, 27, 1, 12, 15, 1,
                    25, 27, 1, 25, 27, 1, 3, 15, 1, 26, 27, 1, 26, 27, 1, 28, 27, 1, 27,
                    27, 1, 4, 14, 1, 29, 27, 1, 29, 27, 1, 5, 14, 1, 30, 27, 1, 30, 15,
                    1, 13, 27, 1, 13, 15, 1, 31, 27, 1, 31, 27, 1, 6, 15, 1, 32, 27, 1,
                    32, 27, 1, 38, 27, 1, 8, 27, 1, 42, 14, 1, 39, 27, 1, 39, 27, 1, 41,
                    14, 1, 40, 27, 1, 40, 27, 1, 9, 12, 1, 50, 18, 1, 50, 27, 1, 50, 12,
                    1, 52, 27, 1, 52, 12, 1, 16, 27, 1, 16, 12, 1, 43, 27, 1, 43, 27, 1,
                    45, 12, 1, 44, 27, 1, 44, 27, 1, 10, 19, 1, 17, 27, 1, 17, 19, 1, 46,
                    27, 1, 46, 27, 1, 48, 19, 1, 47, 27, 1, 47, 27, 1, 11,
                ];
                static REDUCE_OFFSETS: &[u32] = &[
                    0, 0, 0, 0, 3, 6, 6, 9, 12, 15, 18, 18, 30, 30, 42, 51, 54, 63, 66,
                    66, 66, 75, 81, 84, 90, 93, 96, 99, 99, 105, 108, 108, 114, 114, 114,
                    120, 126, 129, 135, 135, 138, 138, 141, 144, 150, 153, 153, 159, 162,
                    162, 171, 177, 183, 189, 192, 198, 201, 201, 201, 207, 213, 216, 222,
                    225, 225, 225,
                ];
                static SHIFT_TERM_FOLDS: &[u32] = &[
                    13, 16777234, 14, 33554451, 15, 67108885, 16, 50331670, 17, 67108885,
                    18, 50331670, 32, 16777252, 34, 33620005, 41, 16777265, 42, 16777267,
                ];
                let mut shift_term_fold_cursor = 0usize;
                let num_rules = 54usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(RULE_NAMES[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: RULE_LENGTHS[i] as usize,
                        });
                }
                let num_states = 65usize;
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
                debug_assert_eq!(shift_term_fold_cursor, SHIFT_TERM_FOLDS.len());
                static CHAIN_STATE_META: &[u16] = &[
                    12, 13, 2, 19, 20, 2, 33, 34, 2, 57, 58, 5,
                ];
                static CHAIN_STEPS: &[u16] = &[
                    32780, 16, 12, 16, 12, 16, 20, 21, 22, 23, 24,
                ];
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
        