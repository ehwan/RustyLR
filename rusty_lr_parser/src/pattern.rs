#[cfg(feature = "playground-bindings")]
use crate::grammar::bindings::Part::{Item, List, Separator};
use crate::terminal_info::TerminalName;

use crate::symbol::MappedSymbol;
use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::production::ShiftReduceOrder;

use super::error::ParseError;
use super::grammar::Grammar;
use super::grammar::Terminal;
use super::nonterminal_info::{NonTerminalInfo, Rule};

use crate::parser::location::Located;
use crate::parser::location::Location;

use std::collections::BTreeSet;

use proc_macro2::TokenStream;

use quote::{ToTokens, quote};

/// Some regex pattern
#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub enum PatternInternal {
    Ident(Located<String>),
    /// Internal left-recursive valued one-or-more core shared across greedy/lazy `Plus` and `Star`.
    PlusInner(Box<Pattern>),
    /// One-or-more repetition (`lazy == false` for `P+`, `lazy == true` for `P+?`).
    Plus(Box<Pattern>, bool),
    /// Zero-or-more repetition (`lazy == false` for `P*`, `lazy == true` for `P*?`).
    Star(Box<Pattern>, bool),
    /// Zero-or-one repetition (`lazy == false` for `P?`, `lazy == true` for `P??`).
    Question(Box<Pattern>, bool),
    /// Inclusive finite bounds and the DFS exit preference.
    Counted(Box<Pattern>, usize, usize, bool),
    Exclamation(Box<Pattern>),
    TerminalSet(bool, BTreeSet<Terminal>),
    Group(Vec<Vec<Pattern>>),
    Byte(Located<u8>),
    ByteString(Located<Vec<u8>>),
    Char(Located<char>),
    String(Located<String>),
    /// Internal left-recursive separated one-or-more core shared across greedy/lazy `$sep`.
    SepPlusInner(Box<Pattern>, Box<Pattern>),
    Sep {
        base: Box<Pattern>,
        delimiter: Box<Pattern>,
        at_least_one: bool,
        lazy: bool,
        trailing: bool,
    },
}

#[derive(Debug, Clone)]
pub struct Pattern {
    pub internal: PatternInternal,
    /// for debug and generating pretty message
    /// A_Star -> A*
    /// A_Exclamation -> A!
    /// A_Question -> A?
    /// ...
    pub pretty_name: String,
}
impl std::hash::Hash for Pattern {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.internal.hash(state);
    }
}
impl std::cmp::PartialEq for Pattern {
    fn eq(&self, other: &Self) -> bool {
        self.internal == other.internal
    }
}
impl std::cmp::Eq for Pattern {}

#[derive(Clone)]
pub struct PatternToToken {
    /// only for internal usage; generating name like A_star, A_plus, A_question
    pub name: Located<String>,
    /// actual token for the pattern
    pub symbol: Symbol<TerminalSymbol<Terminal>, usize>,
    /// ruletype for this pattern
    pub ruletype: Option<TokenStream>,
    /// implicit mapto derived from its parent pattern (e.g. 'A' from A+, 'A' from A*!)
    pub mapto: Option<Located<String>>,
}

impl PatternToToken {
    fn terminal(
        grammar: &Grammar,
        terminal: Terminal,
        location: Location,
        mapto: Option<Located<String>>,
    ) -> Self {
        // Quantifiers embed this name inside a Rust identifier. A range's display
        // text and the r# prefix of a raw identifier cannot appear there.
        let name = match &grammar.terminals[terminal].name {
            TerminalName::Ident(s) => crate::utils::ident_fragment(s).to_owned(),
            TerminalName::CharRange(..) => format!("_Terminal{terminal}"),
        };
        Self {
            name: Located::new(name, location),
            symbol: Symbol::Terminal(TerminalSymbol::Terminal(terminal)),
            ruletype: Some(grammar.token_typename.clone()),
            mapto,
        }
    }
}

impl Pattern {
    /// Small counts retain linear shift compression. Wider ranges share
    /// power-of-two blocks. Each length has exactly one decomposition, unlike
    /// an independent optional for each possible extra item.
    fn counted(
        &self,
        grammar: &mut Grammar,
        location: Location,
        item: PatternToToken,
        min: usize,
        max: usize,
        lazy: bool,
    ) -> PatternToToken {
        use crate::nonterminal_info::ReduceAction;
        use rusty_lr_core::parser::nonterminal::NonTerminalType;

        let ty = item
            .ruletype
            .as_ref()
            .map(|t| quote!(Vec<#t,__RustyLRAllocator>));
        let order = if lazy {
            ShiftReduceOrder::ReduceFirst
        } else {
            ShiftReduceOrder::ShiftFirst
        };
        let production = |symbols: Vec<_>, action, exit: bool| Rule {
            tokens: symbols
                .into_iter()
                .enumerate()
                .map(|(i, symbol)| MappedSymbol {
                    symbol,
                    mapto: Some(Located::new(format!("__token{i}"), Location::CallSite)),
                    location: Location::CallSite,
                    reduce_action_chains: Vec::new(),
                })
                .collect(),
            reduce_action: ty.is_some().then_some(action),
            separator_location: Location::CallSite,
            prec: None,
            dprec: None,
            shift_reduce_order: exit.then_some(order),
            #[cfg(feature = "playground-bindings")]
            syntax: Default::default(),
            is_used: true,
        };
        let mut add = |rules| {
            let index = grammar.nonterminals.len();
            let name = Located::new(format!("_Counted{index}"), location);
            grammar.nonterminals.push(NonTerminalInfo {
                ruletype_boxed: false,
                name: name.clone(),
                pretty_name: self.pretty_name.clone(),
                ruletype: ty.clone(),
                rules,
                root_location: Some(location),
                protected: false,
                nonterm_type: Some(NonTerminalType::Group),
            });
            #[cfg(feature = "playground-bindings")]
            grammar.record_counted(index, item.symbol);
            grammar
                .nonterminals_index
                .insert(name.value().clone(), index);
            PatternToToken {
                name,
                symbol: Symbol::NonTerminal(index),
                ruletype: ty.clone(),
                mapto: item.mapto.clone(),
            }
        };

        let fixed = |count, exit| {
            let action = match count {
                0 => ReduceAction::VecEmpty,
                1 => ReduceAction::VecInit(0),
                _ => ReduceAction::VecCollect,
            };
            production(vec![item.symbol; count], action, exit)
        };
        if min == max || max <= 8 {
            return add((min..=max).map(|n| fixed(n, min != max)).collect());
        }

        // For p = the highest power of two <= k, split [0,k] into the
        // disjoint ranges [0,p-1] and p + [0,k-p]. Both residual ranges
        // are smaller, and identical residuals use the same nonterminal.
        let width = max - min;
        let mut needed = BTreeSet::new();
        let mut pending = vec![width];
        while let Some(k) = pending.pop() {
            if k > 0 && needed.insert(k) {
                let p = 1 << k.ilog2();
                pending.extend([p - 1, k - p]);
            }
        }
        let mut blocks = std::collections::BTreeMap::new();
        for exp in 1..=width.ilog2() {
            let size = 1usize << exp;
            let rule = if size == 2 {
                fixed(2, false)
            } else {
                production(vec![blocks[&(size / 2)]; 2], ReduceAction::VecConcat, false)
            };
            blocks.insert(size, add(vec![rule]).symbol);
        }
        let mut ranges = std::collections::BTreeMap::new();
        for k in needed {
            let rules = if k == 1 {
                vec![fixed(0, true), fixed(1, true)]
            } else {
                let p = 1usize << k.ilog2();
                let shorter = production(vec![ranges[&(p - 1)]], ReduceAction::Identity(0), true);
                let longer = if p == k {
                    production(vec![blocks[&p]], ReduceAction::Identity(0), true)
                } else {
                    production(
                        vec![blocks[&p], ranges[&(k - p)]],
                        ReduceAction::VecConcat,
                        true,
                    )
                };
                vec![shorter, longer]
            };
            let range = add(rules);
            if min == 0 && k == width {
                return range;
            }
            ranges.insert(k, range.symbol);
        }
        let prefix = blocks
            .get(&min)
            .copied()
            .unwrap_or_else(|| add(vec![fixed(min, false)]).symbol);
        add(vec![production(
            vec![prefix, ranges[&width]],
            ReduceAction::VecConcat,
            false,
        )])
    }

    /// Cache wrapper for `to_token_impl`.
    pub(crate) fn to_token(
        &self,
        grammar: &mut Grammar,
        pattern_cache: &mut rusty_lr_core::hash::HashMap<Pattern, PatternToToken>,
        root_location: Location,
    ) -> Result<PatternToToken, ParseError> {
        if let Some(existing) = pattern_cache.get(self) {
            return Ok(existing.clone());
        }
        let ret = self.to_token_impl(grammar, pattern_cache, root_location)?;
        pattern_cache.insert(self.clone(), ret.clone());
        Ok(ret)
    }
    /// Converts the `Pattern` to a `Token`.
    /// This generates a new non-terminal if needed,
    /// and returns a `PatternToToken` which contains the token's ruletype, variable name, and the token itself.
    ///
    /// *Note*
    /// When converting `PatternArgs` to `Pattern`,
    /// if any exclamation mark `!` is present,
    /// it will be put in the innermost pattern.
    /// e.g. Pattern like `A+?!` will be converted to `A!+?`
    fn to_token_impl(
        &self,
        grammar: &mut Grammar,
        pattern_cache: &mut rusty_lr_core::hash::HashMap<Pattern, PatternToToken>,
        root_location: Location,
    ) -> Result<PatternToToken, ParseError> {
        use crate::nonterminal_info::ReduceAction;
        use rusty_lr_core::parser::nonterminal::NonTerminalType;

        match &self.internal {
            PatternInternal::Ident(ident) => {
                if ident.value().as_str() == crate::utils::ERROR_NAME {
                    // special case for error token
                    return Ok(PatternToToken {
                        name: ident.clone(),
                        symbol: Symbol::Terminal(TerminalSymbol::Error),
                        ruletype: None,
                        mapto: Some(ident.clone()),
                    });
                }

                // check if this ident is either name of terminal or nonterminal
                if let Some(term_idx) = grammar
                    .terminals_index
                    .get(&TerminalName::Ident(ident.value().clone()))
                {
                    Ok(PatternToToken::terminal(
                        grammar,
                        *term_idx,
                        ident.location(),
                        Some(ident.clone()),
                    ))
                } else if let Some(nonterm_idx) =
                    grammar.nonterminals_index.get(ident.value().as_str())
                {
                    // nonterminal
                    let nonterminal = &grammar.nonterminals[*nonterm_idx];
                    Ok(PatternToToken {
                        name: ident.clone(),
                        symbol: Symbol::NonTerminal(*nonterm_idx),
                        ruletype: nonterminal.ruletype.clone(),
                        mapto: Some(ident.clone()),
                    })
                } else {
                    Err(ParseError::TerminalNotDefined(ident.location()))
                }
            }
            PatternInternal::Counted(pattern, min, max, lazy) => {
                let item = pattern.to_token(grammar, pattern_cache, root_location)?;
                Ok(self.counted(grammar, root_location, item, *min, *max, *lazy))
            }
            PatternInternal::PlusInner(pattern) => {
                let base_rule = pattern.to_token(grammar, pattern_cache, root_location)?;
                let base_typename = base_rule
                    .ruletype
                    .as_ref()
                    .expect("PlusInner is only constructed for valued patterns");
                let newrule_idx = grammar.nonterminals.len();
                let newrule_name_str =
                    format!("_{}PlusInner{}", base_rule.name.value(), newrule_idx);
                let newrule_name = Located::new(newrule_name_str, root_location);

                let line1 = Rule {
                    tokens: vec![MappedSymbol {
                        symbol: base_rule.symbol,
                        mapto: Some(Located::new("A".to_string(), Location::CallSite)),
                        location: Location::CallSite,
                        reduce_action_chains: Vec::new(),
                    }],
                    reduce_action: Some(ReduceAction::VecInit(0)),
                    separator_location: Location::CallSite,
                    prec: None,
                    dprec: None,
                    shift_reduce_order: None,
                    #[cfg(feature = "playground-bindings")]
                    syntax: Default::default(),
                    is_used: true,
                };
                let line2 = Rule {
                    tokens: vec![
                        MappedSymbol {
                            symbol: Symbol::NonTerminal(newrule_idx),
                            mapto: Some(Located::new("Ap".to_string(), Location::CallSite)),
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        },
                        MappedSymbol {
                            symbol: base_rule.symbol,
                            mapto: Some(Located::new("A".to_string(), Location::CallSite)),
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        },
                    ],
                    reduce_action: Some(ReduceAction::VecPush {
                        vec_idx: 0,
                        elem_idx: 1,
                    }),
                    separator_location: Location::CallSite,
                    prec: None,
                    dprec: None,
                    shift_reduce_order: None,
                    #[cfg(feature = "playground-bindings")]
                    syntax: Default::default(),
                    is_used: true,
                };

                let nonterm_info = NonTerminalInfo {
                    ruletype_boxed: false,
                    name: newrule_name.clone(),
                    pretty_name: self.pretty_name.clone(),
                    ruletype: Some(quote! {Vec<#base_typename,__RustyLRAllocator>}),
                    rules: vec![line1, line2],
                    root_location: Some(root_location),
                    protected: false,
                    nonterm_type: Some(NonTerminalType::PlusLeft),
                };
                grammar.nonterminals.push(nonterm_info);
                #[cfg(feature = "playground-bindings")]
                grammar.record_list(newrule_idx, &[&[Item], &[List, Item]]);
                grammar
                    .nonterminals_index
                    .insert(newrule_name.value().clone(), newrule_idx);

                Ok(PatternToToken {
                    name: newrule_name,
                    symbol: Symbol::NonTerminal(newrule_idx),
                    ruletype: Some(quote! {Vec<#base_typename,__RustyLRAllocator>}),
                    mapto: base_rule.mapto.clone(),
                })
            }
            PatternInternal::Plus(pattern, lazy) => {
                let base_rule = pattern.to_token(grammar, pattern_cache, root_location)?;
                let order = Some(if *lazy {
                    ShiftReduceOrder::ReduceFirst
                } else {
                    ShiftReduceOrder::ShiftFirst
                });
                let suffix = if *lazy { "PlusLazy" } else { "Plus" };

                if let Some(base_typename) = &base_rule.ruletype {
                    // Wrap the left-recursive core in a dedicated exit non-terminal
                    // so shift/reduce boundaries stay consistent (Shift = greedy, Reduce = lazy)
                    // even across multi-token suffixes and consecutive quantifiers.
                    let inner_rule = Pattern {
                        internal: PatternInternal::PlusInner(pattern.clone()),
                        pretty_name: format!("{}+", pattern.pretty_name),
                    }
                    .to_token(grammar, pattern_cache, root_location)?;

                    let newrule_idx = grammar.nonterminals.len();
                    let newrule_name = Located::new(
                        format!("_{}{}{}", base_rule.name.value(), suffix, newrule_idx),
                        root_location,
                    );
                    let exit_line = Rule {
                        tokens: vec![MappedSymbol {
                            symbol: inner_rule.symbol,
                            mapto: Some(Located::new("__token0".to_string(), Location::CallSite)),
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        }],
                        reduce_action: Some(ReduceAction::Identity(0)),
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: order,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };
                    let nonterm_info = NonTerminalInfo {
                        ruletype_boxed: false,
                        name: newrule_name.clone(),
                        pretty_name: self.pretty_name.clone(),
                        ruletype: Some(quote! {Vec<#base_typename,__RustyLRAllocator>}),
                        rules: vec![exit_line],
                        root_location: Some(root_location),
                        protected: false,
                        nonterm_type: Some(NonTerminalType::Plus),
                    };
                    grammar.nonterminals.push(nonterm_info);
                    #[cfg(feature = "playground-bindings")]
                    grammar.record_list(newrule_idx, &[&[List]]);
                    grammar
                        .nonterminals_index
                        .insert(newrule_name.value().clone(), newrule_idx);

                    Ok(PatternToToken {
                        name: newrule_name,
                        symbol: Symbol::NonTerminal(newrule_idx),
                        ruletype: Some(quote! {Vec<#base_typename,__RustyLRAllocator>}),
                        mapto: base_rule.mapto.clone(),
                    })
                } else {
                    // Keep right-recursive desugaring so line1 (`A+ -> A`)
                    // is directly the exit production carrying `shift_reduce_order`.
                    // A+ -> A Ap
                    //     | A
                    let newrule_idx = grammar.nonterminals.len();
                    let newrule_name_str =
                        format!("_{}{}{}", base_rule.name.value(), suffix, newrule_idx);
                    let newrule_name = Located::new(newrule_name_str, root_location);

                    let line1 = Rule {
                        tokens: vec![MappedSymbol {
                            symbol: base_rule.symbol,
                            mapto: None,
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        }],
                        reduce_action: None,
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: order,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };
                    let line2 = Rule {
                        tokens: vec![
                            MappedSymbol {
                                symbol: base_rule.symbol,
                                mapto: None,
                                location: Location::CallSite,
                                reduce_action_chains: Vec::new(),
                            },
                            MappedSymbol {
                                symbol: Symbol::NonTerminal(newrule_idx),
                                mapto: None,
                                location: Location::CallSite,
                                reduce_action_chains: Vec::new(),
                            },
                        ],
                        reduce_action: None,
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: None,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };

                    let nonterm_info = NonTerminalInfo {
                        ruletype_boxed: false,
                        name: newrule_name.clone(),
                        pretty_name: self.pretty_name.clone(),
                        ruletype: None,
                        rules: vec![line1, line2],
                        root_location: Some(root_location),
                        protected: false,
                        nonterm_type: Some(NonTerminalType::PlusRight),
                    };
                    grammar.nonterminals.push(nonterm_info);
                    #[cfg(feature = "playground-bindings")]
                    grammar.record_list(newrule_idx, &[&[Item], &[Item, List]]);
                    grammar
                        .nonterminals_index
                        .insert(newrule_name.value().clone(), newrule_idx);

                    Ok(PatternToToken {
                        name: newrule_name,
                        symbol: Symbol::NonTerminal(newrule_idx),
                        ruletype: None,
                        mapto: base_rule.mapto.clone(),
                    })
                }
            }
            PatternInternal::Star(pattern, lazy) => {
                let base_rule = pattern.to_token(grammar, pattern_cache, root_location)?;
                let order = Some(if *lazy {
                    ShiftReduceOrder::ReduceFirst
                } else {
                    ShiftReduceOrder::ShiftFirst
                });
                let suffix = if *lazy { "StarLazy" } else { "Star" };

                let plus_rule = if base_rule.ruletype.is_some() {
                    Pattern {
                        internal: PatternInternal::PlusInner(pattern.clone()),
                        pretty_name: format!("{}+", pattern.pretty_name),
                    }
                } else {
                    // For valueless right-recursive repetitions, propagate `lazy` so subsequent
                    // items after the first also follow the same greedy/lazy order.
                    Pattern {
                        internal: PatternInternal::Plus(pattern.clone(), *lazy),
                        pretty_name: if *lazy {
                            format!("{}+?", pattern.pretty_name)
                        } else {
                            format!("{}+", pattern.pretty_name)
                        },
                    }
                }
                .to_token(grammar, pattern_cache, root_location)?;

                let newrule_idx = grammar.nonterminals.len();
                let newrule_name = Located::new(
                    format!("_{}{}{}", base_rule.name.value(), suffix, newrule_idx),
                    root_location,
                );

                if let Some(base_typename) = &base_rule.ruletype {
                    // typename exist, make new rule with typename Vec<base_typename>
                    // A* -> A+ { Ap }
                    //     |    { vec![] }
                    let line1 = Rule {
                        tokens: vec![MappedSymbol {
                            symbol: plus_rule.symbol,
                            mapto: Some(Located::new("__token0".to_string(), Location::CallSite)),
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        }],
                        reduce_action: Some(ReduceAction::Identity(0)),
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: order,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };
                    let line2 = Rule {
                        tokens: vec![],
                        reduce_action: Some(ReduceAction::VecEmpty),
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: order,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };

                    let nonterm_info = NonTerminalInfo {
                        ruletype_boxed: false,
                        name: newrule_name.clone(),
                        pretty_name: self.pretty_name.clone(),
                        ruletype: Some(quote! {Vec<#base_typename,__RustyLRAllocator>}),
                        rules: vec![line1, line2],
                        root_location: Some(root_location),
                        protected: false,
                        nonterm_type: Some(NonTerminalType::Star),
                    };
                    grammar.nonterminals.push(nonterm_info);
                    #[cfg(feature = "playground-bindings")]
                    grammar.record_list(newrule_idx, &[&[List], &[]]);
                    grammar
                        .nonterminals_index
                        .insert(newrule_name.value().clone(), newrule_idx);

                    Ok(PatternToToken {
                        name: newrule_name,
                        symbol: Symbol::NonTerminal(newrule_idx),
                        ruletype: Some(quote! {Vec<#base_typename,__RustyLRAllocator>}),
                        mapto: base_rule.mapto.clone(),
                    })
                } else {
                    // typename not exist, make new rule with typename ()
                    // A* -> A+
                    //     |
                    let line1 = Rule {
                        tokens: vec![MappedSymbol {
                            symbol: plus_rule.symbol,
                            mapto: None,
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        }],
                        reduce_action: None,
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: order,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };
                    let line2 = Rule {
                        tokens: vec![],
                        reduce_action: None,
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: order,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };
                    let nonterm_info = NonTerminalInfo {
                        ruletype_boxed: false,
                        name: newrule_name.clone(),
                        pretty_name: self.pretty_name.clone(),
                        ruletype: None,
                        rules: vec![line1, line2],
                        root_location: Some(root_location),
                        protected: false,
                        nonterm_type: Some(NonTerminalType::Star),
                    };
                    grammar.nonterminals.push(nonterm_info);
                    #[cfg(feature = "playground-bindings")]
                    grammar.record_list(newrule_idx, &[&[List], &[]]);
                    grammar
                        .nonterminals_index
                        .insert(newrule_name.value().clone(), newrule_idx);

                    Ok(PatternToToken {
                        name: newrule_name,
                        symbol: Symbol::NonTerminal(newrule_idx),
                        ruletype: None,
                        mapto: base_rule.mapto.clone(),
                    })
                }
            }
            PatternInternal::Question(pattern, lazy) => {
                let base_rule = pattern.to_token(grammar, pattern_cache, root_location)?;
                let order = Some(if *lazy {
                    ShiftReduceOrder::ReduceFirst
                } else {
                    ShiftReduceOrder::ShiftFirst
                });
                let suffix = if *lazy { "QuestionLazy" } else { "Question" };
                let newrule_idx = grammar.nonterminals.len();
                let newrule_name = Located::new(
                    format!("_{}{}{}", base_rule.name.value(), suffix, newrule_idx),
                    root_location,
                );

                if let Some(base_typename) = &base_rule.ruletype {
                    // typename exist, make new rule with typename Option<base_typename>
                    // A? -> A { Some(A) }
                    //     |   { None }
                    let line1 = Rule {
                        tokens: vec![MappedSymbol {
                            symbol: base_rule.symbol,
                            mapto: Some(Located::new("A".to_string(), Location::CallSite)),
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        }],
                        reduce_action: Some(ReduceAction::OptionSome(0)),
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: None,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };
                    let line2 = Rule {
                        tokens: vec![],
                        reduce_action: Some(ReduceAction::OptionNone),
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: order,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };

                    let nonterm_info = NonTerminalInfo {
                        ruletype_boxed: false,
                        name: newrule_name.clone(),
                        pretty_name: self.pretty_name.clone(),
                        ruletype: Some(quote! {Option<#base_typename>}),
                        rules: vec![line1, line2],
                        root_location: Some(root_location),
                        protected: false,
                        nonterm_type: Some(NonTerminalType::Optional),
                    };
                    grammar.nonterminals.push(nonterm_info);
                    grammar
                        .nonterminals_index
                        .insert(newrule_name.value().clone(), newrule_idx);

                    Ok(PatternToToken {
                        name: newrule_name,
                        symbol: Symbol::NonTerminal(newrule_idx),
                        ruletype: Some(quote! {Option<#base_typename>}),
                        mapto: base_rule.mapto.clone(),
                    })
                } else {
                    // typename not exist, make new rule with typename ()
                    // A? -> A
                    //     |
                    let line1 = Rule {
                        tokens: vec![MappedSymbol {
                            symbol: base_rule.symbol,
                            mapto: None,
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        }],
                        reduce_action: None,
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: None,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };
                    let line2 = Rule {
                        tokens: vec![],
                        reduce_action: None,
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: order,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };

                    let nonterm_info = NonTerminalInfo {
                        ruletype_boxed: false,
                        name: newrule_name.clone(),
                        pretty_name: self.pretty_name.clone(),
                        ruletype: None,
                        rules: vec![line1, line2],
                        root_location: Some(root_location),
                        protected: false,
                        nonterm_type: Some(NonTerminalType::Optional),
                    };
                    grammar.nonterminals.push(nonterm_info);
                    grammar
                        .nonterminals_index
                        .insert(newrule_name.value().clone(), newrule_idx);

                    Ok(PatternToToken {
                        name: newrule_name,
                        symbol: Symbol::NonTerminal(newrule_idx),
                        ruletype: None,
                        mapto: base_rule.mapto.clone(),
                    })
                }
            }

            PatternInternal::Exclamation(pattern) => {
                let mut base_rule = pattern.to_token(grammar, pattern_cache, root_location)?;
                base_rule.ruletype = None;
                Ok(base_rule)
            }
            PatternInternal::TerminalSet(negate, terminal_set) => {
                let terminals = if *negate {
                    grammar.negate_terminal_set(terminal_set)
                } else {
                    terminal_set.clone()
                };
                if terminals.len() == 1 {
                    let terminal = terminals.into_iter().next().unwrap();
                    return Ok(PatternToToken::terminal(
                        grammar,
                        terminal,
                        root_location,
                        None,
                    ));
                }

                let newrule_idx = grammar.nonterminals.len();
                let newrule_name = Located::new(format!("_TermSet{}", newrule_idx), root_location);
                let mut rules = Vec::with_capacity(terminal_set.len());
                for terminal in terminals {
                    let rule = Rule {
                        tokens: vec![MappedSymbol {
                            symbol: Symbol::Terminal(TerminalSymbol::Terminal(terminal)),
                            mapto: Some(Located::new("__token0".to_string(), Location::CallSite)),
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        }],
                        reduce_action: Some(ReduceAction::Identity(0)),
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: None,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };
                    rules.push(rule);
                }
                let nonterm_info = NonTerminalInfo {
                    ruletype_boxed: false,
                    name: newrule_name.clone(),
                    pretty_name: self.pretty_name.clone(),
                    ruletype: Some(grammar.token_typename.clone()),
                    rules,
                    root_location: Some(root_location),
                    protected: false,
                    nonterm_type: Some(NonTerminalType::TerminalSet),
                };
                grammar.nonterminals.push(nonterm_info);
                grammar
                    .nonterminals_index
                    .insert(newrule_name.value().clone(), newrule_idx);

                Ok(PatternToToken {
                    name: newrule_name,
                    symbol: Symbol::NonTerminal(newrule_idx),
                    ruletype: Some(grammar.token_typename.clone()),
                    mapto: None,
                })
            }
            PatternInternal::Group(group) => {
                debug_assert!(group.len() > 0);

                let mut ruletypes = Vec::with_capacity(group.len());
                let mut rules = Vec::with_capacity(group.len());

                for line in group {
                    // Consider parenthesis-ed group of patterns
                    // ( A B C D ... )
                    // if there are no pattern holding a value, then the RuleType of the group is None
                    // if there is only one pattern holding a value, T, then the RuleType of the group is T
                    // otherwise, the RuleType of the group is (T1, T2, T3, ...) where T1 T2 T3 ... are the RuleType of the patterns holding a value

                    let mut elements = Vec::with_capacity(line.len());
                    for child in line.iter() {
                        elements.push(child.to_token(grammar, pattern_cache, root_location)?);
                    }
                    let mut tokens = Vec::with_capacity(line.len());
                    // indices of children that have ruletype
                    let mut ruletype_child_idxs = Vec::with_capacity(line.len());
                    for (child_idx, child) in elements.iter().enumerate() {
                        tokens.push(MappedSymbol {
                            symbol: child.symbol,
                            mapto: Some(Located::new(
                                format!("__token{child_idx}"),
                                Location::CallSite,
                            )),
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        });
                        if child.ruletype.is_some() {
                            ruletype_child_idxs.push(child_idx);
                        }
                    }

                    let (cur_rule, cur_ruletype) = match ruletype_child_idxs.len() {
                        0 => {
                            let rule = Rule {
                                tokens,
                                reduce_action: None,
                                separator_location: Location::CallSite,
                                prec: None,
                                dprec: None,
                                shift_reduce_order: None,
                                #[cfg(feature = "playground-bindings")]
                                syntax: Default::default(),
                                is_used: true,
                            };
                            (rule, None)
                        }

                        1 => {
                            let unique_child_idx = ruletype_child_idxs[0];
                            // let (typename, mapto) =
                            //     &elements[unique_child_idx].ruletype_map.as_ref().unwrap();
                            let rule = Rule {
                                tokens,
                                reduce_action: Some(ReduceAction::Identity(unique_child_idx)),
                                separator_location: Location::CallSite,
                                prec: None,
                                dprec: None,
                                shift_reduce_order: None,
                                #[cfg(feature = "playground-bindings")]
                                syntax: Default::default(),
                                is_used: true,
                            };
                            let ruletype = elements[unique_child_idx].ruletype.clone();
                            (rule, ruletype)
                        }

                        _ => {
                            let mut typename = TokenStream::new();

                            for &child_idx in &ruletype_child_idxs {
                                let child_typename = elements[child_idx].ruletype.as_ref().unwrap();
                                typename.extend(quote! { #child_typename, });
                            }
                            let typename = quote! {(#typename)};
                            let rule = Rule {
                                tokens,
                                reduce_action: Some(ReduceAction::Tuple(ruletype_child_idxs)),
                                separator_location: Location::CallSite,
                                prec: None,
                                dprec: None,
                                shift_reduce_order: None,
                                #[cfg(feature = "playground-bindings")]
                                syntax: Default::default(),
                                is_used: true,
                            };
                            (rule, Some(typename))
                        }
                    };

                    rules.push(cur_rule);
                    ruletypes.push(cur_ruletype);
                }

                let mut ruletype_it = ruletypes.into_iter();
                let mut ruletype = ruletype_it.next().unwrap();
                let ruletype_s = ruletype.as_ref().map(|t| t.to_string());
                for r in ruletype_it {
                    let r_s = r.as_ref().map(|t| t.to_string());
                    if ruletype_s != r_s {
                        ruletype = None;
                        for rule in &mut rules {
                            rule.reduce_action = None;
                        }
                        break;
                    }
                }
                let newrule_idx = grammar.nonterminals.len();
                let newrule_name = Located::new(format!("_Group{}", newrule_idx), root_location);
                let nonterm_info = NonTerminalInfo {
                    ruletype_boxed: false,
                    name: newrule_name.clone(),
                    pretty_name: self.pretty_name.clone(),
                    ruletype: ruletype.clone(),
                    rules,
                    root_location: Some(root_location),
                    protected: false,
                    nonterm_type: Some(NonTerminalType::Group),
                };
                grammar.nonterminals.push(nonterm_info);
                grammar
                    .nonterminals_index
                    .insert(newrule_name.value().clone(), newrule_idx);

                Ok(PatternToToken {
                    name: newrule_name,
                    symbol: Symbol::NonTerminal(newrule_idx),
                    ruletype,
                    mapto: None,
                })
            }

            PatternInternal::Byte(l) => {
                let idx = grammar.get_terminal_index_from_char(*l.value() as char);
                let name_str = format!("_LiteralByte{}", idx);

                Ok(PatternToToken {
                    name: Located::new(name_str, root_location),
                    symbol: Symbol::Terminal(TerminalSymbol::Terminal(idx)),
                    ruletype: Some(grammar.token_typename.clone()),
                    mapto: None,
                })
            }
            PatternInternal::ByteString(s) => {
                let newrule_idx = grammar.nonterminals.len();
                let newrule_name_str = format!("_LiteralString{}", newrule_idx);
                let vec = s.value();

                let str_loc = s.location();

                let rule = Rule {
                    tokens: vec
                        .iter()
                        .map(|ch| {
                            let term_id = grammar.get_terminal_index_from_char(*ch as char);
                            MappedSymbol {
                                symbol: Symbol::Terminal(TerminalSymbol::Terminal(term_id)),
                                mapto: None,
                                location: str_loc,
                                reduce_action_chains: Vec::new(),
                            }
                        })
                        .collect(),
                    reduce_action: None,
                    separator_location: Location::CallSite,
                    prec: None,
                    dprec: None,
                    shift_reduce_order: None,
                    #[cfg(feature = "playground-bindings")]
                    syntax: Default::default(),
                    is_used: true,
                };

                let newrule_name = Located::new(newrule_name_str, str_loc);
                let nonterm_info = NonTerminalInfo {
                    ruletype_boxed: false,
                    name: newrule_name.clone(),
                    pretty_name: syn::LitByteStr::new(s.value(), proc_macro2::Span::call_site())
                        .to_token_stream()
                        .to_string(),
                    ruletype: None,
                    rules: vec![rule],
                    root_location: Some(str_loc),
                    protected: false,
                    nonterm_type: Some(NonTerminalType::LiteralString),
                };
                grammar.nonterminals.push(nonterm_info);
                grammar
                    .nonterminals_index
                    .insert(newrule_name.value().clone(), newrule_idx);

                Ok(PatternToToken {
                    name: newrule_name,
                    symbol: Symbol::NonTerminal(newrule_idx),
                    ruletype: Some(quote! { &'static [u8] }),
                    mapto: None,
                })
            }
            PatternInternal::Char(ch) => {
                let idx = grammar.get_terminal_index_from_char(*ch.value());
                let name_str = format!("_LiteralChar{}", idx);

                Ok(PatternToToken {
                    name: Located::new(name_str, root_location),
                    symbol: Symbol::Terminal(TerminalSymbol::Terminal(idx)),
                    ruletype: Some(grammar.token_typename.clone()),
                    mapto: None,
                })
            }
            PatternInternal::String(s) => {
                let newrule_idx = grammar.nonterminals.len();
                let str_loc = s.location();
                let newrule_name_str = format!("_LiteralString{}", newrule_idx);

                let rule = Rule {
                    tokens: s
                        .value()
                        .chars()
                        .map(|ch| {
                            let term_id = grammar.get_terminal_index_from_char(ch);
                            MappedSymbol {
                                symbol: Symbol::Terminal(TerminalSymbol::Terminal(term_id)),
                                mapto: None,
                                location: str_loc,
                                reduce_action_chains: Vec::new(),
                            }
                        })
                        .collect(),
                    reduce_action: None,
                    separator_location: Location::CallSite,
                    prec: None,
                    dprec: None,
                    shift_reduce_order: None,
                    #[cfg(feature = "playground-bindings")]
                    syntax: Default::default(),
                    is_used: true,
                };

                let newrule_name = Located::new(newrule_name_str, str_loc);
                let nonterm_info = NonTerminalInfo {
                    ruletype_boxed: false,
                    name: newrule_name.clone(),
                    pretty_name: s.to_token_stream().to_string(),
                    ruletype: None,
                    rules: vec![rule],
                    root_location: Some(str_loc),
                    protected: false,
                    nonterm_type: Some(NonTerminalType::LiteralString),
                };
                grammar.nonterminals.push(nonterm_info);
                grammar
                    .nonterminals_index
                    .insert(newrule_name.value().clone(), newrule_idx);

                Ok(PatternToToken {
                    name: newrule_name,
                    symbol: Symbol::NonTerminal(newrule_idx),
                    ruletype: Some(quote! { &'static str }),
                    mapto: None,
                })
            }

            PatternInternal::SepPlusInner(base, del) => {
                let base_rule = base.to_token(grammar, pattern_cache, root_location)?;
                let del = del.to_token(grammar, pattern_cache, root_location)?;
                let ty = base_rule
                    .ruletype
                    .as_ref()
                    .map(|t| quote! {Vec<#t,__RustyLRAllocator>});
                let binding = |name: &str| {
                    ty.as_ref()
                        .map(|_| Located::new(name.to_owned(), Location::CallSite))
                };
                let newrule_idx = grammar.nonterminals.len();
                let newrule_name = Located::new(
                    format!("_{}SepPlusInner{}", base_rule.name.value(), newrule_idx),
                    root_location,
                );

                let rule1 = Rule {
                    tokens: vec![MappedSymbol {
                        symbol: base_rule.symbol,
                        mapto: binding("__token0"),
                        location: Location::CallSite,
                        reduce_action_chains: Vec::new(),
                    }],
                    reduce_action: ty.is_some().then_some(ReduceAction::VecInit(0)),
                    separator_location: Location::CallSite,
                    prec: None,
                    dprec: None,
                    shift_reduce_order: None,
                    #[cfg(feature = "playground-bindings")]
                    syntax: Default::default(),
                    is_used: true,
                };
                let rule2 = Rule {
                    tokens: vec![
                        MappedSymbol {
                            symbol: Symbol::NonTerminal(newrule_idx),
                            mapto: binding("__token0"),
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        },
                        MappedSymbol {
                            symbol: del.symbol,
                            mapto: None,
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        },
                        MappedSymbol {
                            symbol: base_rule.symbol,
                            mapto: binding("__token1"),
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        },
                    ],
                    reduce_action: ty.is_some().then_some(ReduceAction::VecPush {
                        vec_idx: 0,
                        elem_idx: 2,
                    }),
                    separator_location: Location::CallSite,
                    prec: None,
                    dprec: None,
                    shift_reduce_order: None,
                    #[cfg(feature = "playground-bindings")]
                    syntax: Default::default(),
                    is_used: true,
                };

                let nonterm_info = NonTerminalInfo {
                    ruletype_boxed: false,
                    name: newrule_name.clone(),
                    pretty_name: self.pretty_name.clone(),
                    ruletype: ty.clone(),
                    rules: vec![rule1, rule2],
                    root_location: Some(root_location),
                    protected: false,
                    nonterm_type: Some(NonTerminalType::PlusLeft),
                };
                grammar.nonterminals.push(nonterm_info);
                #[cfg(feature = "playground-bindings")]
                grammar.record_list(newrule_idx, &[&[Item], &[List, Separator, Item]]);
                grammar
                    .nonterminals_index
                    .insert(newrule_name.value().clone(), newrule_idx);

                Ok(PatternToToken {
                    name: newrule_name,
                    symbol: Symbol::NonTerminal(newrule_idx),
                    ruletype: ty.clone(),
                    mapto: base_rule.mapto.clone(),
                })
            }

            PatternInternal::Sep {
                base,
                delimiter: del,
                at_least_one,
                lazy,
                trailing,
            } => {
                let base_rule = base.to_token(grammar, pattern_cache, root_location)?;
                let order = Some(if *lazy {
                    ShiftReduceOrder::ReduceFirst
                } else {
                    ShiftReduceOrder::ShiftFirst
                });
                let suffix = match (*at_least_one, *lazy) {
                    (true, false) => "SepPlus",
                    (true, true) => "SepPlusLazy",
                    (false, false) => "SepStar",
                    (false, true) => "SepStarLazy",
                };

                if !trailing && *at_least_one && base_rule.ruletype.is_none() {
                    // Keep right-recursive desugaring so rule1 (`Sep -> A`)
                    // is directly the exit production carrying `shift_reduce_order`.
                    let del = del.to_token(grammar, pattern_cache, root_location)?;
                    let newrule_idx = grammar.nonterminals.len();
                    let newrule_name = Located::new(
                        format!("_{}{}{}", base_rule.name.value(), suffix, newrule_idx),
                        root_location,
                    );
                    let rule1 = Rule {
                        tokens: vec![MappedSymbol {
                            symbol: base_rule.symbol,
                            mapto: None,
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        }],
                        reduce_action: None,
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: order,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };
                    let rule2 = Rule {
                        tokens: vec![
                            MappedSymbol {
                                symbol: base_rule.symbol,
                                mapto: None,
                                location: Location::CallSite,
                                reduce_action_chains: Vec::new(),
                            },
                            MappedSymbol {
                                symbol: del.symbol,
                                mapto: None,
                                location: Location::CallSite,
                                reduce_action_chains: Vec::new(),
                            },
                            MappedSymbol {
                                symbol: Symbol::NonTerminal(newrule_idx),
                                mapto: None,
                                location: Location::CallSite,
                                reduce_action_chains: Vec::new(),
                            },
                        ],
                        reduce_action: None,
                        separator_location: Location::CallSite,
                        prec: None,
                        dprec: None,
                        shift_reduce_order: None,
                        #[cfg(feature = "playground-bindings")]
                        syntax: Default::default(),
                        is_used: true,
                    };

                    let nonterm_info = NonTerminalInfo {
                        ruletype_boxed: false,
                        name: newrule_name.clone(),
                        pretty_name: self.pretty_name.clone(),
                        ruletype: None,
                        rules: vec![rule1, rule2],
                        root_location: Some(root_location),
                        protected: false,
                        nonterm_type: Some(NonTerminalType::PlusRight),
                    };
                    grammar.nonterminals.push(nonterm_info);
                    #[cfg(feature = "playground-bindings")]
                    grammar.record_list(newrule_idx, &[&[Item], &[Item, Separator, List]]);
                    grammar
                        .nonterminals_index
                        .insert(newrule_name.value().clone(), newrule_idx);

                    return Ok(PatternToToken {
                        name: newrule_name,
                        symbol: Symbol::NonTerminal(newrule_idx),
                        ruletype: None,
                        mapto: base_rule.mapto.clone(),
                    });
                }

                // A trailing separator is an exit from a nonempty list, never
                // a recursive step. Sharing the left-recursive core lets the
                // parser shift Sep before deciding between another item and
                // the end of the list, even when items have no value.
                let inner = if *trailing || base_rule.ruletype.is_some() {
                    Pattern {
                        internal: PatternInternal::SepPlusInner(base.clone(), del.clone()),
                        pretty_name: format!("$sep({}, {}, +)", base.pretty_name, del.pretty_name),
                    }
                } else {
                    Pattern {
                        internal: PatternInternal::Sep {
                            base: base.clone(),
                            delimiter: del.clone(),
                            at_least_one: true,
                            lazy: *lazy,
                            trailing: false,
                        },
                        pretty_name: format!(
                            "$sep({}, {}, +{})",
                            base.pretty_name,
                            del.pretty_name,
                            if *lazy { "?" } else { "" }
                        ),
                    }
                }
                .to_token(grammar, pattern_cache, root_location)?;

                let valued = inner.ruletype.is_some();
                let exit = |symbols: Vec<_>, action| Rule {
                    tokens: symbols
                        .into_iter()
                        .enumerate()
                        .map(|(i, symbol)| MappedSymbol {
                            symbol,
                            mapto: (valued && i == 0)
                                .then(|| Located::new("__token0".to_string(), Location::CallSite)),
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        })
                        .collect(),
                    reduce_action: valued.then_some(action),
                    separator_location: Location::CallSite,
                    prec: None,
                    dprec: None,
                    shift_reduce_order: order,
                    #[cfg(feature = "playground-bindings")]
                    syntax: Default::default(),
                    is_used: true,
                };
                let mut rules = vec![exit(vec![inner.symbol], ReduceAction::Identity(0))];
                if *trailing {
                    let separator = del.to_token(grammar, pattern_cache, root_location)?;
                    rules.push(exit(
                        vec![inner.symbol, separator.symbol],
                        ReduceAction::Identity(0),
                    ));
                }
                if !at_least_one {
                    rules.push(exit(vec![], ReduceAction::VecEmpty));
                }
                let index = grammar.nonterminals.len();
                let name = Located::new(
                    format!("_{}{}{}", base_rule.name.value(), suffix, index),
                    root_location,
                );
                grammar.nonterminals.push(NonTerminalInfo {
                    ruletype_boxed: false,
                    name: name.clone(),
                    pretty_name: self.pretty_name.clone(),
                    ruletype: inner.ruletype.clone(),
                    rules,
                    root_location: Some(root_location),
                    protected: false,
                    nonterm_type: Some(if *at_least_one {
                        NonTerminalType::Plus
                    } else {
                        NonTerminalType::Star
                    }),
                });
                #[cfg(feature = "playground-bindings")]
                grammar.record_list(
                    index,
                    match (*trailing, *at_least_one) {
                        (false, true) => &[&[List]],
                        (false, false) => &[&[List], &[]],
                        (true, true) => &[&[List], &[List, Separator]],
                        (true, false) => &[&[List], &[List, Separator], &[]],
                    },
                );
                grammar
                    .nonterminals_index
                    .insert(name.value().clone(), index);
                Ok(PatternToToken {
                    name,
                    symbol: Symbol::NonTerminal(index),
                    ruletype: inner.ruletype,
                    mapto: base_rule.mapto,
                })
            }
        }
    }
}
