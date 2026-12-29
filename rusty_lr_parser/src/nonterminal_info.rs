use std::collections::BTreeSet;

use super::symbol::MappedSymbol;
use crate::parser::location::Located;
use crate::parser::location::Location;
use proc_macro2::TokenStream;

#[derive(Debug, Clone)]
pub struct CustomReduceAction {
    pub body: TokenStream,
    idents_used: BTreeSet<String>,
    /// A discarded result still determines the return type of an inlined action.
    pub(crate) discarded_type: Option<TokenStream>,
}

impl CustomReduceAction {
    fn fetch_idents(set: &mut BTreeSet<String>, ts: TokenStream) {
        for token in ts {
            match token {
                proc_macro2::TokenTree::Group(g) => {
                    Self::fetch_idents(set, g.stream());
                }
                proc_macro2::TokenTree::Ident(i) => {
                    set.insert(i.to_string());
                }
                _ => {}
            }
        }
    }
    pub fn new(body: TokenStream) -> Self {
        let mut idents_used = BTreeSet::new();
        Self::fetch_idents(&mut idents_used, body.clone());
        Self {
            body,
            idents_used,
            discarded_type: None,
        }
    }
    pub(crate) fn contains_ident(&self, name: &str) -> bool {
        self.idents_used.contains(name)
    }
}

#[derive(Debug, Clone)]
pub enum ReduceAction {
    /// User-written reduce action as a TokenStream.
    Custom(CustomReduceAction),
    /// Auto-generated or simplified action returning `tokens[idx]` unchanged.
    Identity(usize),
    /// Pattern-generated action constructing `vec![tokens[idx]]`.
    VecInit(usize),
    /// Collect all RHS values in input order for a fixed repetition prefix.
    VecCollect,
    /// Join adjacent counted blocks without cloning semantic values.
    VecConcat,
    /// Pattern-generated action appending to a Vec: `{ tokens[vec_idx].push(tokens[elem_idx]); tokens[vec_idx] }`.
    VecPush { vec_idx: usize, elem_idx: usize },
    /// Pattern-generated action constructing an empty `vec![]`.
    VecEmpty,
    /// Pattern-generated action wrapping `tokens[idx]` in `Some(...)`.
    OptionSome(usize),
    /// Pattern-generated action producing `None`.
    OptionNone,
    /// Pattern-generated action constructing a tuple `(tokens[i1], tokens[i2], ...)`.
    Tuple(Vec<usize>),
}

impl ReduceAction {
    pub fn new_custom(body: TokenStream) -> Self {
        ReduceAction::Custom(CustomReduceAction::new(body))
    }
    pub fn is_identity(&self) -> bool {
        matches!(self, ReduceAction::Identity(_))
    }
    pub fn is_custom(&self) -> bool {
        matches!(self, ReduceAction::Custom(_))
    }
    pub fn is_pure_pattern(&self) -> bool {
        !self.is_custom()
    }
}

#[derive(Clone)]
pub struct Rule {
    pub tokens: Vec<MappedSymbol>,
    /// reduce action called when this rule is reduced
    pub reduce_action: Option<ReduceAction>,
    /// span of '|' or ':' before this production rule
    pub separator_location: Location,
    /// %prec definition
    pub prec: Option<Located<rusty_lr_core::production::Precedence>>,
    /// %dprec definition
    pub dprec: Option<Located<usize>>,
    /// optional preferred shift/reduce exploration order for unresolved conflicts in DFS GLR
    pub shift_reduce_order: Option<rusty_lr_core::production::ShiftReduceOrder>,

    /// in `Grammar::build_grammar()`, some production rules will be optimized out and deleted
    pub(crate) is_used: bool,
}

impl Rule {
    pub fn location(&self) -> Location {
        let begin = self.separator_location.clone();
        if let Some(token) = self.tokens.last() {
            let end = &token.location;
            begin.merge(&end)
        } else {
            begin
        }
    }
    fn token_matches_ident(&self, idx: usize, name: &str) -> bool {
        match self.tokens.get(idx).and_then(|t| t.mapto.as_ref()) {
            Some(mapto) => mapto.value().as_str() == name,
            None => name == format!("__rustylr_data_{idx}"),
        }
    }

    /// Returns the local variable identifier bound for `tokens[idx]` in emitted reduce functions.
    pub(crate) fn token_binding_ident(&self, idx: usize) -> proc_macro2::Ident {
        match &self.tokens[idx].mapto {
            Some(mapto) => quote::format_ident!("{}", mapto.value()),
            None => quote::format_ident!("__rustylr_data_{}", idx),
        }
    }

    pub fn reduce_action_contains_ident(&self, name: &str) -> bool {
        match self.reduce_action.as_ref() {
            Some(ReduceAction::Custom(custom)) => custom.contains_ident(name),
            Some(
                ReduceAction::Identity(idx)
                | ReduceAction::VecInit(idx)
                | ReduceAction::OptionSome(idx),
            ) => self.token_matches_ident(*idx, name),
            Some(ReduceAction::VecPush { vec_idx, elem_idx }) => {
                self.token_matches_ident(*vec_idx, name)
                    || self.token_matches_ident(*elem_idx, name)
            }
            Some(ReduceAction::VecCollect | ReduceAction::VecConcat) => {
                (0..self.tokens.len()).any(|i| self.token_matches_ident(i, name))
            }
            Some(ReduceAction::Tuple(indices)) => indices
                .iter()
                .any(|&idx| self.token_matches_ident(idx, name)),
            Some(ReduceAction::VecEmpty | ReduceAction::OptionNone) | None => false,
        }
    }
}

pub struct NonTerminalInfo {
    pub name: Located<String>,

    /// Name of auto generated rule are in the format of `__AutoRule ...`
    /// So we need other abbreviation for auto generated rules.
    pub pretty_name: String,

    /// The rule type of this non-terminal
    pub ruletype: Option<TokenStream>,

    /// Whether the rule type of this non-terminal should be boxed in the Data enum
    pub ruletype_boxed: bool,

    /// Every set of production rules
    pub rules: Vec<Rule>,

    /// If this non-terminal is auto-generated by other patterns,
    /// the location of that pattern is stored here for error reporting.
    pub(crate) root_location: Option<Location>,

    /// protected from optimization removal
    pub(crate) protected: bool,

    /// if this non-terminal is auto-generated, the pattern that generated this rule.
    /// This field is used in rusty_lr_core/tree.rs to unwrap left/right recursion parsing tree into flat array.
    pub(crate) nonterm_type: Option<rusty_lr_core::parser::nonterminal::NonTerminalType>,
}

impl NonTerminalInfo {
    pub fn is_auto_generated(&self) -> bool {
        self.root_location.is_some()
    }
    /// only for auto-generated rules
    /// returns the location of the pattern that generated this rule
    pub fn root_location(&self) -> Option<Location> {
        self.root_location
    }

    /// if this non-terminal is protected from optimization; will not be automatically deleted
    pub(crate) fn is_protected(&self) -> bool {
        self.protected
    }
}
