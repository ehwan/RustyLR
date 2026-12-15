use proc_macro2::TokenStream;
use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::hash::HashMap;
use rusty_lr_core::production::Precedence;
use std::collections::BTreeSet;

use crate::error::Info;
use crate::error::ParseError;
use crate::error::Warning;
use crate::nonterminal_info::CustomReduceAction;
use crate::nonterminal_info::NonTerminalInfo;
use crate::nonterminal_info::ReduceAction;
use crate::nonterminal_info::Rule;
use crate::parser::args::IdentOrLiteral;
use crate::parser::args::TableLayout;
use crate::parser::location::Located;
use crate::parser::location::Location;
use crate::rangeresolver::RangeResolver;
use crate::symbol::MappedSymbol;
use crate::terminal_info::TerminalInfo;
use crate::terminal_info::TerminalName;
use crate::utils;

mod diagnostics;
mod emit;
mod input;
mod optimize;
pub mod rendered_diagnostics;
#[cfg(test)]
mod tests;
mod type_inference;

pub use rendered_diagnostics::{DiagnosticLabel, DiagnosticLevel, RenderedDiagnostic};

pub struct TerminalClassDefinition {
    pub terminals: Vec<Terminal>,
    /// counter for only terminal clasas (have more than 1 terminal)
    /// dummy if it is single-terminal class
    pub multiterm_counter: usize,

    /// compressed ranges, only if %tokentype is char or u8
    pub ranges: Vec<(u32, u32)>,

    /// Whether this class's data was used in any reduce action
    pub data_used: bool,
}

/// type alias just for readability
pub type TerminalClass = usize;
pub type Terminal = usize;

pub struct CustomSingleReduceAction {
    pub body: CustomReduceAction,
    pub input_type: Option<(String, TokenStream)>,
    pub input_location: Option<String>,
    pub output_type: Option<TokenStream>,
}

/// Concrete runtime table layout resolved after state construction.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ResolvedTableLayout {
    /// Direct 2D flat arrays (`DirectDenseTables`) with compile-time constant strides.
    DirectDense,
    /// Row-local span-compressed dense arrays (`DenseFlatTables`).
    DenseFlat,
    /// Sorted per-row sparse slices (`SparseFlatTables`).
    SparseFlat,
}

impl ResolvedTableLayout {
    pub const fn is_dense(self) -> bool {
        !matches!(self, Self::SparseFlat)
    }
}

pub struct Grammar {
    /// %moduleprefix, "rusty_lr" for normal use
    pub(crate) module_prefix: TokenStream,

    /// %tokentype
    pub(crate) token_typename: TokenStream,
    pub(crate) is_tokentype_boxed: bool,

    /// %userdata
    pub(crate) userdata_typename: TokenStream,

    /// %error
    pub(crate) error_typename: TokenStream,

    /// %start
    pub(crate) start_rule_names: Vec<Located<String>>,

    pub terminals: Vec<TerminalInfo>,
    /// ident -> index map for terminals
    pub terminals_index: HashMap<TerminalName, Terminal>,

    /// %left, %right, or %precedence for each precedence level
    pub precedence_types: Vec<Located<Option<rusty_lr_core::production::Associativity>>>,

    /// precedence levels; line number of %left, %right, or %precedence directive
    pub precedence_levels: HashMap<IdentOrLiteral, Located<usize>>,

    /// rule definitions
    pub nonterminals: Vec<NonTerminalInfo>,
    /// ident - index map for non-terminals
    pub nonterminals_index: HashMap<String, usize>,

    /// whether to generate LALR parser
    pub lalr: bool,

    /// whether to generate GLR parser
    pub glr: bool,

    /// if %tokentype is `char` or `u8`
    pub is_char: bool,
    pub is_u8: bool,

    /// Whether grammar and table optimization passes are enabled.
    /// This is false when `%nooptim` is used.
    pub optimize: bool,
    pub builder: rusty_lr_core::builder::Grammar<TerminalSymbol<TerminalClass>, usize>,
    pub states:
        Vec<rusty_lr_core::parser::state::IntermediateState<TerminalSymbol<TerminalClass>, usize>>,

    /// set of terminals for each terminal class
    pub terminal_classes: Vec<TerminalClassDefinition>,
    /// id of teminal class for each terminal
    pub terminal_class_id: Vec<TerminalClass>,
    /// class id for terminal that does not belong to any class
    pub other_terminal_class_id: TerminalClass,

    pub other_used: bool,
    pub error_used: bool,

    /// terminal index of other_terminals
    /// `other_terminal` can be only used by [^ term ...] pattern,
    /// to indicate *other terminals* not defined in this grammar.
    pub other_terminal_index: Terminal,

    /// character range resolver;
    pub range_resolver: RangeResolver,

    /// Resolved runtime table layout chosen from `self.layout` and table footprint heuristics.
    pub resolved_layout: ResolvedTableLayout,
    pub layout: TableLayout,
    pub dense_limit: usize,

    /// type for location
    pub location_typename: TokenStream,

    /// precedence level of error token
    pub error_precedence: Option<usize>,

    /// See `MappedSymbol::reduce_action_chains` for more details.
    /// This is actual body of each reduce action in the chain.
    pub custom_reduce_actions: Vec<CustomSingleReduceAction>,

    pub span_manager: crate::parser::location::SpanManager,

    pub warnings: Vec<Warning>,
    pub infos: Vec<Info>,
    pub allowed_diagnostics: HashMap<String, Vec<Option<ResolvedAllowTarget>>>,
}

#[derive(Debug, Clone)]
pub enum ResolvedAllowTarget {
    Name(String),
    Terminals(BTreeSet<Terminal>),
}

impl Grammar {
    fn rule_id_to_indices(&self, mut rule_idx: usize) -> Option<(usize, usize)> {
        // Rule ids are assigned by walking non-terminals in storage order; keep the inverse
        // mapping local so table analyses can talk back to the editable grammar.
        for (nonterm_idx, nonterm) in self.nonterminals.iter().enumerate() {
            if rule_idx < nonterm.rules.len() {
                return Some((nonterm_idx, rule_idx));
            }
            rule_idx -= nonterm.rules.len();
        }
        None
    }

    fn create_builder_from_current_rules(
        &self,
    ) -> rusty_lr_core::builder::Grammar<TerminalSymbol<TerminalClass>, usize> {
        let mut grammar: rusty_lr_core::builder::Grammar<TerminalSymbol<TerminalClass>, usize> =
            rusty_lr_core::builder::Grammar::new();

        for (term_idx, term_info) in self.terminals.iter().enumerate() {
            if let Some(level) = &term_info.precedence {
                let class = self.terminal_class_id[term_idx];
                if !grammar.add_precedence(TerminalSymbol::Terminal(class), *level.value()) {
                    unreachable!("set_reduce_type error");
                }
            }
        }
        if let Some(level) = self.error_precedence {
            if !grammar.add_precedence(TerminalSymbol::Error, level) {
                unreachable!("set_reduce_type error");
            }
        }
        grammar.set_precedence_types(self.precedence_types.iter().map(|op| *op.value()).collect());

        for (nonterm_id, nonterm) in self.nonterminals.iter().enumerate() {
            for rule in nonterm.rules.iter() {
                let tokens = rule
                    .tokens
                    .iter()
                    .map(|token_mapped| token_mapped.symbol)
                    .collect();

                grammar.add_rule_with_shift_reduce_order(
                    nonterm_id,
                    tokens,
                    rule.prec
                        .map(Located::into_value)
                        .unwrap_or(Precedence::None),
                    rule.dprec.map_or(0, Located::into_value),
                    rule.shift_reduce_order,
                );
            }
        }

        grammar
    }

    fn is_optional_epsilon_self_loop_candidate(
        &self,
        nonterm_idx: usize,
        local_rule_idx: usize,
    ) -> bool {
        let nonterm = &self.nonterminals[nonterm_idx];
        let rule = &nonterm.rules[local_rule_idx];

        // Only RustyLR-created optional symbols have known branch semantics; user-written
        // nullable productions may contain intentional actions and must not be rewritten.
        if nonterm.nonterm_type
            != Some(rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            || !nonterm.is_auto_generated()
            || nonterm.is_protected()
        {
            return false;
        }

        // The dangerous closure edge must come from the empty branch itself.  Non-empty
        // branches consume input and therefore cannot be the zero-progress cycle we are fixing.
        rule.tokens.is_empty()
    }

    fn rule_uses_positional_bison_variables(rule: &Rule) -> bool {
        // Expanding an optional occurrence changes token positions.  Named bindings remain stable,
        // but already-rewritten `$n` or `@n` identifiers would point at the wrong symbol.
        (0..rule.tokens.len()).any(|idx| {
            rule.reduce_action_contains_ident(&format!("__rustylr_data_{idx}"))
                || rule.reduce_action_contains_ident(&format!("__rustylr_location_{idx}"))
        })
    }

    fn can_expand_optional_occurrence(rule: &Rule, token_idx: usize) -> bool {
        let token = &rule.tokens[token_idx];

        // Existing reduce-action chains mean another optimization has semantic work attached to
        // this exact symbol occurrence, so leave it intact instead of guessing how to distribute it.
        if !token.reduce_action_chains.is_empty() {
            return false;
        }

        // Structured pattern actions reference RHS symbols by index; rewriting the RHS shape
        // would require remapping those indices, so keep this conservative pass focused on
        // custom/empty actions.
        if rule
            .reduce_action
            .as_ref()
            .is_some_and(ReduceAction::is_pure_pattern)
        {
            return false;
        }

        if Self::rule_uses_positional_bison_variables(rule) {
            return false;
        }

        if let Some(mapto) = &token.mapto {
            // If the optional's value or location is observed, replacing it with a present/absent
            // structural branch would change the user's reduce action contract.
            if rule.reduce_action_contains_ident(mapto.value().as_str())
                || rule.reduce_action_contains_ident(&utils::location_variable_name(
                    mapto.value().as_str(),
                ))
            {
                return false;
            }
        }

        true
    }

    fn mapped_symbol_pretty_name(&self, token: &MappedSymbol) -> String {
        match token.symbol {
            Symbol::Terminal(term) => self.class_pretty_name_list(term, 5),
            Symbol::NonTerminal(nonterm) => self.nonterm_pretty_name(nonterm),
        }
    }

    fn production_pretty_name(&self, nonterm_idx: usize, tokens: &[MappedSymbol]) -> String {
        // Keep this close to the generated grammar comment format so the diagnostic explains the
        // exact table-level rewrite without exposing internal rule ids.
        let lhs = self.nonterm_pretty_name(nonterm_idx);
        if tokens.is_empty() {
            format!("{lhs} ->")
        } else {
            let rhs = tokens
                .iter()
                .map(|token| self.mapped_symbol_pretty_name(token))
                .collect::<Vec<_>>()
                .join(" ");
            format!("{lhs} -> {rhs}")
        }
    }

    fn expand_optional_occurrences(&mut self, optional_idx: usize) -> bool {
        let Some(present_token) = self.nonterminals[optional_idx]
            .rules
            .iter()
            .find(|rule| rule.tokens.len() == 1)
            .map(|rule| rule.tokens[0].clone())
        else {
            return false;
        };

        let mut changed = false;
        for nonterm_idx in 0..self.nonterminals.len() {
            if nonterm_idx == optional_idx {
                continue;
            }

            let old_rules = std::mem::take(&mut self.nonterminals[nonterm_idx].rules);
            let mut new_rules = Vec::with_capacity(old_rules.len());

            for rule in old_rules {
                if !rule
                    .tokens
                    .iter()
                    .any(|token| token.symbol == Symbol::NonTerminal(optional_idx))
                {
                    new_rules.push(rule);
                    continue;
                }

                let mut variants = vec![Rule {
                    tokens: Vec::with_capacity(rule.tokens.len()),
                    ..rule.clone()
                }];
                let mut expanded_this_rule = false;
                let mut can_keep_expanding = true;

                for (token_idx, token) in rule.tokens.iter().enumerate() {
                    if token.symbol != Symbol::NonTerminal(optional_idx) {
                        for variant in &mut variants {
                            variant.tokens.push(token.clone());
                        }
                        continue;
                    }

                    if !Self::can_expand_optional_occurrence(&rule, token_idx) {
                        for variant in &mut variants {
                            variant.tokens.push(token.clone());
                        }
                        can_keep_expanding = false;
                        continue;
                    }

                    // Split the occurrence into its absent branch and its present branch.  The
                    // parent action does not observe the optional value, so the present branch
                    // carries only the underlying grammar symbol.
                    let mut present = present_token.clone();
                    present.mapto = None;
                    present.location = token.location;

                    let mut present_variants = variants.clone();
                    for variant in &mut present_variants {
                        variant.tokens.push(present.clone());
                    }
                    variants.extend(present_variants);
                    expanded_this_rule = true;
                }

                if expanded_this_rule && can_keep_expanding {
                    changed = true;
                    self.infos.push(Info::GlrOptionalExpanded {
                        nonterm_name: self.nonterminals[nonterm_idx].name.clone(),
                        rule_location: rule.location(),
                        before: self.production_pretty_name(nonterm_idx, &rule.tokens),
                        after: variants
                            .iter()
                            .map(|variant| {
                                self.production_pretty_name(nonterm_idx, &variant.tokens)
                            })
                            .collect(),
                    });
                    new_rules.extend(variants);
                } else {
                    new_rules.push(rule);
                }
            }

            self.nonterminals[nonterm_idx].rules = new_rules;
        }

        let still_referenced = self.nonterminals.iter().any(|nonterm| {
            nonterm.rules.iter().any(|rule| {
                rule.tokens
                    .iter()
                    .any(|token| token.symbol == Symbol::NonTerminal(optional_idx))
            })
        });
        if changed && !still_referenced {
            // Once every occurrence has been structurally expanded, the generated helper has no
            // remaining parser role and can be left empty for the normal cleanup path.
            self.nonterminals[optional_idx].rules.clear();
        }

        changed
    }

    fn optional_expansion_error_context(
        &self,
        optional_idx: usize,
    ) -> Option<(Location, String, String)> {
        for nonterm in &self.nonterminals {
            for rule in &nonterm.rules {
                for (token_idx, token) in rule.tokens.iter().enumerate() {
                    if token.symbol != Symbol::NonTerminal(optional_idx) {
                        continue;
                    }

                    let production = self.production_pretty_name(
                        *self.nonterminals_index.get(nonterm.name.value()).unwrap(),
                        &rule.tokens,
                    );
                    let help = format!(
                        "Rewrite `{production}` explicitly into one production without the optional branch and one production with the optional branch present."
                    );

                    if !token.reduce_action_chains.is_empty() {
                        return Some((
                            rule.location(),
                            format!(
                                "`{production}` has reduce-action chains attached to the optional occurrence"
                            ),
                            help,
                        ));
                    }
                    if matches!(rule.reduce_action, Some(ReduceAction::Identity(_))) {
                        return Some((
                            rule.location(),
                            format!(
                                "`{production}` uses an identity reduce action whose positional result would change"
                            ),
                            help,
                        ));
                    }
                    if rule
                        .reduce_action
                        .as_ref()
                        .is_some_and(ReduceAction::is_pure_pattern)
                    {
                        return Some((
                            rule.location(),
                            format!(
                                "`{production}` uses a structured pattern reduce action whose positional indices would change"
                            ),
                            help,
                        ));
                    }
                    if Self::rule_uses_positional_bison_variables(rule) {
                        return Some((
                            rule.location(),
                            format!(
                                "`{production}` uses positional `$n` or `@n` references, so expansion would change token numbering"
                            ),
                            help,
                        ));
                    }
                    if let Some(mapto) = &token.mapto {
                        if rule.reduce_action_contains_ident(mapto.value().as_str()) {
                            return Some((
                                rule.location(),
                                format!(
                                    "`{production}` reads the optional value `{}` in its reduce action",
                                    mapto.value()
                                ),
                                help,
                            ));
                        }
                        if rule.reduce_action_contains_ident(&utils::location_variable_name(
                            mapto.value().as_str(),
                        )) {
                            return Some((
                                rule.location(),
                                format!(
                                    "`{production}` reads the optional location `@{}` in its reduce action",
                                    mapto.value()
                                ),
                                help,
                            ));
                        }
                    }

                    if !Self::can_expand_optional_occurrence(rule, token_idx) {
                        return Some((
                            rule.location(),
                            format!("`{production}` cannot be expanded without changing semantics"),
                            help,
                        ));
                    }
                }
            }
        }
        None
    }

    fn glr_nullable_cycle_error(
        &self,
        state_idx: usize,
        nonterm_idx: usize,
        local_rule_idx: usize,
    ) -> ParseError {
        let nonterm = &self.nonterminals[nonterm_idx];
        let rule = &nonterm.rules[local_rule_idx];
        let nullable_rule = self.production_pretty_name(nonterm_idx, &rule.tokens);

        let default_location = nonterm.root_location.unwrap_or_else(|| rule.location());
        let (location, reason, help) = match nonterm.nonterm_type {
            Some(rusty_lr_core::parser::nonterminal::NonTerminalType::Optional) => {
                self.optional_expansion_error_context(nonterm_idx).unwrap_or_else(|| {
                    (
                        default_location,
                        format!(
                            "`{}` is an optional helper, but no safe occurrence remained for automatic expansion",
                            nonterm.pretty_name
                        ),
                        "Rewrite the optional occurrence explicitly as separate absent and present productions.".to_string(),
                    )
                })
            }
            Some(rusty_lr_core::parser::nonterminal::NonTerminalType::Star) => (
                default_location,
                format!(
                    "`{}` is a zero-or-more repetition helper; `*` denotes an unbounded family of productions and cannot be expanded into a finite replacement here",
                    nonterm.pretty_name
                ),
                "Rewrite the grammar with an explicit non-empty list helper (`P+`) or factor the nullable repetition out of the left-recursive GLR position.".to_string(),
            ),
            _ if nonterm.is_auto_generated() => (
                default_location,
                format!(
                    "`{}` is an auto-generated nullable helper that RustyLR does not know how to expand safely",
                    nonterm.pretty_name
                ),
                "Rewrite the surrounding grammar manually so the nullable helper is not reduced back to the same GLR state without consuming input.".to_string(),
            ),
            _ => (
                rule.location(),
                format!(
                    "`{}` is a user-defined nullable production; RustyLR cannot remove or duplicate its semantic behavior automatically",
                    nullable_rule
                ),
                "Rewrite the grammar manually so this nullable production is not in a GLR reduce cycle, or make the recursive path consume a terminal before returning to the same state.".to_string(),
            ),
        };

        ParseError::GlrNullableReduceCycle {
            location,
            nullable_rule,
            state: state_idx,
            reason,
            help,
        }
    }

    fn find_glr_nullable_reduce_cycle_error(
        &self,
        states: &[rusty_lr_core::builder::State<TerminalSymbol<TerminalClass>, usize>],
    ) -> Option<ParseError> {
        for (state_idx, state) in states.iter().enumerate() {
            for reduce_rules in state.reduce_map.values() {
                for &rule_idx in reduce_rules {
                    let Some((nonterm_idx, local_rule_idx)) = self.rule_id_to_indices(rule_idx)
                    else {
                        continue;
                    };
                    if !self.nonterminals[nonterm_idx].rules[local_rule_idx]
                        .tokens
                        .is_empty()
                    {
                        continue;
                    }
                    if state
                        .shift_goto_map_nonterm
                        .get(&nonterm_idx)
                        .is_some_and(|target| *target == state_idx)
                    {
                        return Some(self.glr_nullable_cycle_error(
                            state_idx,
                            nonterm_idx,
                            local_rule_idx,
                        ));
                    }
                }
            }
        }
        None
    }

    fn expand_glr_epsilon_self_loop_optionals(&mut self) -> Result<(), ParseError> {
        if !self.glr {
            return Ok(());
        }

        // A rewrite can reveal another nullable self-loop through a different optional helper, so
        // iterate to a fixed point while bounding the pass against accidental expansion churn.
        for _ in 0..self.nonterminals.len() {
            let mut builder = self.create_builder_from_current_rules();
            let augmented_idx = *self.nonterminals_index.get(utils::AUGMENTED_NAME).unwrap();
            let mut collector = rusty_lr_core::builder::DiagnosticCollector::new(true);
            let states = if self.lalr {
                builder.build_lalr(augmented_idx, &mut collector)
            } else {
                builder.build(augmented_idx, &mut collector)
            }
            .unwrap_or_else(|err| {
                unreachable!(
                    "Error building grammar during GLR nullable expansion: {:?}",
                    err
                )
            })
            .states;

            let mut rewrite_target = None;
            'states: for (state_idx, state) in states.iter().enumerate() {
                for reduce_rules in state.reduce_map.values() {
                    for &rule_idx in reduce_rules {
                        let Some((nonterm_idx, local_rule_idx)) = self.rule_id_to_indices(rule_idx)
                        else {
                            continue;
                        };
                        if !self
                            .is_optional_epsilon_self_loop_candidate(nonterm_idx, local_rule_idx)
                        {
                            continue;
                        }
                        if state
                            .shift_goto_map_nonterm
                            .iter()
                            .any(|(nonterm, target)| {
                                *nonterm == nonterm_idx && *target == state_idx
                            })
                        {
                            rewrite_target = Some(nonterm_idx);
                            break 'states;
                        }
                    }
                }
            }

            let Some(optional_idx) = rewrite_target else {
                break;
            };
            if !self.expand_optional_occurrences(optional_idx) {
                break;
            }
        }

        let mut builder = self.create_builder_from_current_rules();
        let augmented_idx = *self.nonterminals_index.get(utils::AUGMENTED_NAME).unwrap();
        let mut collector = rusty_lr_core::builder::DiagnosticCollector::new(true);
        let states = if self.lalr {
            builder.build_lalr(augmented_idx, &mut collector)
        } else {
            builder.build(augmented_idx, &mut collector)
        }
        .unwrap_or_else(|err| {
            unreachable!(
                "Error building grammar during GLR nullable cycle validation: {:?}",
                err
            )
        })
        .states;

        if let Some(err) = self.find_glr_nullable_reduce_cycle_error(&states) {
            return Err(err);
        }

        Ok(())
    }

    /// Resolved Rust type for `%tokentype`, after substitutions such as `$tokentype`
    /// and storage modifiers such as `box` have been stripped.
    pub fn token_type(&self) -> &TokenStream {
        &self.token_typename
    }

    /// Whether terminal values are stored as `Box<%tokentype>` in the generated
    /// parser's data enum.
    pub fn token_type_boxed(&self) -> bool {
        self.is_tokentype_boxed
    }

    /// Resolved Rust type for a non-terminal by name, plus whether it is boxed
    /// in the generated parser's data enum.
    pub fn nonterminal_type(&self, name: &str) -> Option<(Option<&TokenStream>, bool)> {
        let index = self.nonterminals_index.get(name)?;
        let nonterminal = &self.nonterminals[*index];
        Some((nonterminal.ruletype.as_ref(), nonterminal.ruletype_boxed))
    }

    /// get rule by ruleid
    pub fn get_rule_by_id(&self, mut rule_idx: usize) -> Option<(&NonTerminalInfo, usize)> {
        for nonterm in self.nonterminals.iter() {
            if rule_idx < nonterm.rules.len() {
                return Some((nonterm, rule_idx));
            }
            rule_idx -= nonterm.rules.len();
        }
        None
    }

    pub fn term_pretty_name(&self, term_idx: Terminal) -> String {
        if term_idx == self.other_terminal_index {
            "<Others>".to_string()
        } else {
            self.terminals[term_idx]
                .name
                .pretty_name(self.is_char, self.is_u8)
        }
    }

    /// returns either 'term' or 'TerminalClassX'
    pub fn class_pretty_name_abbr(&self, class_idx: TerminalClass) -> String {
        let class = &self.terminal_classes[class_idx];
        if class.terminals.len() == 1 {
            // Exactly one terminal (could be character/byte range or ident) is matched. Print it directly.
            self.term_pretty_name(class.terminals[0])
        } else {
            // Matches multiple terminals.
            // Use abbreviated class name to keep diagnostics concise.
            format!("TerminalClass{}", class.multiterm_counter)
        }
    }
    /// returns either 'term' or '[term1, term2, ...]'
    pub fn class_pretty_name_list(
        &self,
        class: TerminalSymbol<TerminalClass>,
        max_len: usize,
    ) -> String {
        let max_len = max_len.max(3);
        match class {
            TerminalSymbol::Error => return "error".to_string(),
            TerminalSymbol::Eof => return "eof".to_string(),
            TerminalSymbol::VirtualStart(i) => return format!("VirtualStart({})", i),
            TerminalSymbol::Terminal(class_idx) => {
                let class = &self.terminal_classes[class_idx];
                let len: usize = class
                    .terminals
                    .iter()
                    .map(|term| self.terminals[*term].name.count())
                    .sum();
                if len == 1 {
                    // Exactly one single-character/token terminal is matched. Print it directly.
                    self.term_pretty_name(class.terminals[0])
                } else if class.terminals.len() < max_len {
                    // Matches a range or multiple terminals (less than max_len).
                    // Wrap in brackets `[...]` to clearly signify a character class/set in diagnostics.
                    let f = self.terminal_classes[class_idx]
                        .terminals
                        .iter()
                        .map(|&term| self.term_pretty_name(term))
                        .collect::<Vec<_>>()
                        .join(", ");
                    format!("[{f}]")
                } else {
                    // Matches a large range or set of terminals. Wrap the truncated list in brackets.
                    let class = &self.terminal_classes[class_idx];
                    let first = class.terminals[0];
                    let second = class.terminals[1];
                    let last = *class.terminals.last().unwrap();

                    let first = self.term_pretty_name(first);
                    let second = self.term_pretty_name(second);
                    let last = self.term_pretty_name(last);
                    format!("[{first}, {second}, ..., {last}]")
                }
            }
        }
    }
    pub fn nonterm_pretty_name(&self, nonterm_idx: usize) -> String {
        self.nonterminals[nonterm_idx].pretty_name.clone()
    }

    /// create the rusty_lr_core::Grammar from the parsed CFGs
    pub fn create_builder(
        &mut self,
    ) -> Result<rusty_lr_core::builder::Grammar<TerminalSymbol<TerminalClass>, usize>, ParseError>
    {
        // This normalization is not an optimization knob: it prevents GLR reduce closure from
        // repeatedly applying an auto-generated optional empty branch without consuming input.
        self.expand_glr_epsilon_self_loop_optionals()?;
        Ok(self.create_builder_from_current_rules())
    }

    /// In deterministic optimized mode, fold unambiguous reduce-only states belonging to pure
    /// auto-generated pattern rules (`VecInit`, `OptionSome`, `VecPush`, and valueless
    /// left-recursive `None`) directly into their incoming shift/goto transitions.
    fn fold_pattern_reduce_states(
        &self,
        states: &mut [rusty_lr_core::parser::state::IntermediateState<
            TerminalSymbol<TerminalClass>,
            usize,
        >],
    ) {
        use rusty_lr_core::parser::table::{FoldAction, IntermediateShift};

        #[derive(Debug, Clone, Copy)]
        enum PatternFoldCandidate {
            Init {
                rule_id: u16,
                nonterm_idx: usize,
                elem_symbol: Symbol<TerminalSymbol<TerminalClass>, usize>,
            },
            InitEmpty {
                rule_id: u16,
                nonterm_idx: usize,
            },
            AppendLoop {
                rule_id: u16,
                nonterm_idx: usize,
                pop_extra: u8,
                elem_symbol: Symbol<TerminalSymbol<TerminalClass>, usize>,
            },
            AppendEmptyLoop {
                rule_id: u16,
                nonterm_idx: usize,
                pop_extra: u8,
            },
        }

        // 1. Identify unambiguous reduce-only states belonging to pure auto-generated patterns.
        let mut candidates: Vec<Option<PatternFoldCandidate>> = Vec::with_capacity(states.len());
        for state in states.iter() {
            if !state.shift_goto_map_term.is_empty()
                || !state.shift_goto_map_nonterm.is_empty()
                || state.reduce_map.is_empty()
            {
                candidates.push(None);
                continue;
            }

            let mut unique_rule: Option<usize> = None;
            let mut single_rule = true;
            for (_, rules) in &state.reduce_map {
                if rules.len() != 1 {
                    single_rule = false;
                    break;
                }
                match unique_rule {
                    None => unique_rule = Some(rules[0]),
                    Some(prev) if prev == rules[0] => {}
                    Some(_) => {
                        single_rule = false;
                        break;
                    }
                }
            }
            let Some(rule_id) = unique_rule.filter(|_| single_rule) else {
                candidates.push(None);
                continue;
            };
            let Ok(rule_id_u16) = u16::try_from(rule_id) else {
                candidates.push(None);
                continue;
            };

            let Some((nonterm_idx, local_rule_id)) = self.rule_id_to_indices(rule_id) else {
                candidates.push(None);
                continue;
            };
            let nonterm = &self.nonterminals[nonterm_idx];
            let rule = &nonterm.rules[local_rule_id];

            if !nonterm.is_auto_generated()
                || rule
                    .tokens
                    .iter()
                    .any(|t| !t.reduce_action_chains.is_empty())
                || rule.prec.is_some()
                || rule.dprec.is_some()
                || rule.shift_reduce_order.is_some()
            {
                candidates.push(None);
                continue;
            }

            let candidate = match (&rule.reduce_action, nonterm.ruletype.is_some()) {
                (Some(ReduceAction::VecInit(0) | ReduceAction::OptionSome(0)), true)
                    if rule.tokens.len() == 1
                        && self.symbol_data_key(rule.tokens[0].symbol).is_some() =>
                {
                    Some(PatternFoldCandidate::Init {
                        rule_id: rule_id_u16,
                        nonterm_idx,
                        elem_symbol: rule.tokens[0].symbol,
                    })
                }
                (
                    Some(ReduceAction::VecPush {
                        vec_idx: 0,
                        elem_idx,
                    }),
                    true,
                ) if rule.tokens.len() >= 2
                    && *elem_idx + 1 == rule.tokens.len()
                    && rule.tokens[0].symbol == Symbol::NonTerminal(nonterm_idx)
                    && rule.tokens.len() - 2 <= u8::MAX as usize
                    && self
                        .symbol_data_key(rule.tokens[*elem_idx].symbol)
                        .is_some() =>
                {
                    Some(PatternFoldCandidate::AppendLoop {
                        rule_id: rule_id_u16,
                        nonterm_idx,
                        pop_extra: (rule.tokens.len() - 2) as u8,
                        elem_symbol: rule.tokens[*elem_idx].symbol,
                    })
                }
                (None, false)
                    if rule.tokens.len() == 1
                        && nonterm.nonterm_type
                            == Some(
                                rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft,
                            ) =>
                {
                    Some(PatternFoldCandidate::InitEmpty {
                        rule_id: rule_id_u16,
                        nonterm_idx,
                    })
                }
                (None, false)
                    if rule.tokens.len() >= 2
                        && rule.tokens[0].symbol == Symbol::NonTerminal(nonterm_idx)
                        && rule.tokens.len() - 2 <= u8::MAX as usize =>
                {
                    Some(PatternFoldCandidate::AppendEmptyLoop {
                        rule_id: rule_id_u16,
                        nonterm_idx,
                        pop_extra: (rule.tokens.len() - 2) as u8,
                    })
                }
                _ => None,
            };
            candidates.push(candidate);
        }

        if candidates.iter().all(Option::is_none) {
            return;
        }

        let valid_next_subset_of_la =
            |states: &[rusty_lr_core::parser::state::IntermediateState<
                TerminalSymbol<TerminalClass>,
                usize,
            >],
             s_next: usize,
             s_r: usize|
             -> bool {
                let la = &states[s_r].reduce_map;
                let la_contains = |term: TerminalSymbol<TerminalClass>| {
                    la.binary_search_by_key(&term, |(t, _)| *t).is_ok()
                };
                states[s_next]
                    .shift_goto_map_term
                    .iter()
                    .all(|(t, _)| la_contains(*t))
                    && states[s_next]
                        .reduce_map
                        .iter()
                        .all(|(t, _)| la_contains(*t))
            };

        let state_handles_error = |states: &[rusty_lr_core::parser::state::IntermediateState<
            TerminalSymbol<TerminalClass>,
            usize,
        >],
                                   s: usize|
         -> bool {
            states[s]
                .shift_goto_map_term
                .binary_search_by_key(&TerminalSymbol::Error, |(t, _)| *t)
                .is_ok()
                || states[s]
                    .reduce_map
                    .binary_search_by_key(&TerminalSymbol::Error, |(t, _)| *t)
                    .is_ok()
        };

        // 2. Build the reverse predecessor graph over pushing transitions.
        let mut pushing_preds: Vec<Vec<usize>> = vec![Vec::new(); states.len()];
        let mut pushing_edges_into: Vec<
            Vec<(
                usize,
                Symbol<TerminalSymbol<TerminalClass>, usize>,
                IntermediateShift<usize>,
            )>,
        > = vec![Vec::new(); states.len()];
        for (src, state) in states.iter().enumerate() {
            for &(term, target) in &state.shift_goto_map_term {
                if matches!(
                    target.fold,
                    FoldAction::None | FoldAction::Init { .. } | FoldAction::InitEmpty { .. }
                ) {
                    if !pushing_preds[target.state].contains(&src) {
                        pushing_preds[target.state].push(src);
                    }
                    pushing_edges_into[target.state].push((src, Symbol::Terminal(term), target));
                }
            }
            for &(nt, target) in &state.shift_goto_map_nonterm {
                if matches!(
                    target.fold,
                    FoldAction::None | FoldAction::Init { .. } | FoldAction::InitEmpty { .. }
                ) {
                    if !pushing_preds[target.state].contains(&src) {
                        pushing_preds[target.state].push(src);
                    }
                    pushing_edges_into[target.state].push((src, Symbol::NonTerminal(nt), target));
                }
            }
        }

        // 3. Pass 1: Fold `AppendLoop` / `AppendEmptyLoop` reduce-only states into self-loops.
        let mut append_rewrites: Vec<(usize, bool, usize, IntermediateShift<usize>)> = Vec::new();
        for s_prev in 0..states.len() {
            let check_append = |sym: Symbol<TerminalSymbol<TerminalClass>, usize>,
                                orig_target: IntermediateShift<usize>|
             -> Option<IntermediateShift<usize>> {
                if orig_target.fold != FoldAction::None {
                    return None;
                }
                let s_r = orig_target.state;
                let (rule_id, nonterm_idx, pop_extra, is_valued) = match candidates[s_r]? {
                    PatternFoldCandidate::AppendLoop {
                        rule_id,
                        nonterm_idx,
                        pop_extra,
                        elem_symbol,
                    } => {
                        if !orig_target.push
                            || matches!(
                                sym,
                                Symbol::Terminal(
                                    TerminalSymbol::Error
                                        | TerminalSymbol::Eof
                                        | TerminalSymbol::VirtualStart(_)
                                )
                            )
                            || self.symbol_data_key(sym) != self.symbol_data_key(elem_symbol)
                        {
                            return None;
                        }
                        (rule_id, nonterm_idx, pop_extra, true)
                    }
                    PatternFoldCandidate::AppendEmptyLoop {
                        rule_id,
                        nonterm_idx,
                        pop_extra,
                    } => {
                        if matches!(
                            sym,
                            Symbol::Terminal(
                                TerminalSymbol::Error
                                    | TerminalSymbol::Eof
                                    | TerminalSymbol::VirtualStart(_)
                            )
                        ) {
                            return None;
                        }
                        (rule_id, nonterm_idx, pop_extra, false)
                    }
                    PatternFoldCandidate::Init { .. } | PatternFoldCandidate::InitEmpty { .. } => {
                        return None;
                    }
                };

                // Walk backwards `pop_extra` steps along unique pushing predecessors to `s_loop`.
                let mut intermediates = Vec::with_capacity(pop_extra as usize);
                let mut cur = s_prev;
                for _ in 0..pop_extra {
                    if cur == 0 || intermediates.contains(&cur) {
                        return None;
                    }
                    intermediates.push(cur);
                    let preds = &pushing_preds[cur];
                    if preds.len() != 1 {
                        return None;
                    }
                    cur = preds[0];
                }
                let s_loop = cur;
                if s_loop == 0 || s_loop == s_r || intermediates.contains(&s_loop) {
                    return None;
                }

                // Every state that can sit directly below `s_loop` on the stack must transition
                // on `nonterm_idx` back to `s_loop` with no fold (and `push == true` when valued).
                let loop_preds = &pushing_preds[s_loop];
                if loop_preds.is_empty() {
                    return None;
                }
                for &s_anc in loop_preds {
                    let loop_target = states[s_anc]
                        .shift_goto_map_nonterm
                        .binary_search_by_key(&nonterm_idx, |(nt, _)| *nt)
                        .ok()
                        .map(|idx| states[s_anc].shift_goto_map_nonterm[idx].1)?;
                    if loop_target.state != s_loop || loop_target.fold != FoldAction::None {
                        return None;
                    }
                    if is_valued && !loop_target.push {
                        return None;
                    }
                }

                // Verify that every pushing transition into `s_loop` places the exact expected
                // semantic value variant (`Vec` for `AppendLoop`, `Empty` for `AppendEmptyLoop`).
                let expected_loop_key = self.symbol_data_key(Symbol::NonTerminal(nonterm_idx));
                for &(_, edge_sym, edge_target) in &pushing_edges_into[s_loop] {
                    if edge_target.fold != FoldAction::None {
                        return None;
                    }
                    if is_valued {
                        if !edge_target.push || self.symbol_data_key(edge_sym) != expected_loop_key
                        {
                            return None;
                        }
                    } else if edge_target.push && self.symbol_data_key(edge_sym).is_some() {
                        return None;
                    }
                }

                // Exact lookahead equivalence: no terminal rejected by `s_r` may be accepted by `s_loop`.
                if !valid_next_subset_of_la(states, s_loop, s_r) {
                    return None;
                }

                // Panic-mode (`error`) unwinding check for popped intermediate states.
                if self.error_used && pop_extra > 0 {
                    let s_loop_shifts_error = states[s_loop]
                        .shift_goto_map_term
                        .binary_search_by_key(&TerminalSymbol::Error, |(t, _)| *t)
                        .is_ok();
                    if !s_loop_shifts_error
                        && intermediates
                            .iter()
                            .any(|&inter| state_handles_error(states, inter))
                    {
                        return None;
                    }
                }

                let new_target = if is_valued {
                    IntermediateShift::with_fold(
                        s_loop,
                        orig_target.push,
                        FoldAction::AppendLoop {
                            rule: rule_id,
                            pop_extra,
                        },
                    )
                } else {
                    IntermediateShift::with_fold(
                        s_loop,
                        false,
                        FoldAction::AppendEmptyLoop {
                            rule: rule_id,
                            pop_extra,
                        },
                    )
                };
                Some(new_target)
            };

            for (entry_idx, &(term, orig_target)) in
                states[s_prev].shift_goto_map_term.iter().enumerate()
            {
                if let Some(new_target) = check_append(Symbol::Terminal(term), orig_target) {
                    append_rewrites.push((s_prev, true, entry_idx, new_target));
                }
            }
            for (entry_idx, &(nt, orig_target)) in
                states[s_prev].shift_goto_map_nonterm.iter().enumerate()
            {
                if let Some(new_target) = check_append(Symbol::NonTerminal(nt), orig_target) {
                    append_rewrites.push((s_prev, false, entry_idx, new_target));
                }
            }
        }

        for (s_prev, is_term, entry_idx, new_target) in append_rewrites {
            if is_term {
                states[s_prev].shift_goto_map_term[entry_idx].1 = new_target;
            } else {
                states[s_prev].shift_goto_map_nonterm[entry_idx].1 = new_target;
            }
        }

        // 4. Pass 2: Fold length-1 `Init` (`VecInit`, `OptionSome`) and `InitEmpty`
        //    (valueless `PlusLeft` base rule) reduce-only states.
        //    Update live (non-terminal gotos before terminal shifts) so we never double-fold
        //    onto a `next_target` that already carries a `FoldAction`.
        for s_prev in 0..states.len() {
            let nonterm_len = states[s_prev].shift_goto_map_nonterm.len();
            for entry_idx in 0..nonterm_len {
                let (nt, orig_target) = states[s_prev].shift_goto_map_nonterm[entry_idx];
                if orig_target.fold != FoldAction::None {
                    continue;
                }
                let s_r = orig_target.state;
                let (nonterm_idx, require_next_push, rewritten_push, fold_action) =
                    match candidates[s_r] {
                        Some(PatternFoldCandidate::Init {
                            rule_id,
                            nonterm_idx,
                            elem_symbol,
                        }) => {
                            if !orig_target.push
                                || nt == nonterm_idx
                                || self.symbol_data_key(Symbol::NonTerminal(nt))
                                    != self.symbol_data_key(elem_symbol)
                            {
                                continue;
                            }
                            (nonterm_idx, true, true, FoldAction::Init { rule: rule_id })
                        }
                        Some(PatternFoldCandidate::InitEmpty {
                            rule_id,
                            nonterm_idx,
                        }) => {
                            if nt == nonterm_idx {
                                continue;
                            }
                            (
                                nonterm_idx,
                                false,
                                false,
                                FoldAction::InitEmpty { rule: rule_id },
                            )
                        }
                        _ => continue,
                    };
                let Ok(next_idx) = states[s_prev]
                    .shift_goto_map_nonterm
                    .binary_search_by_key(&nonterm_idx, |(k, _)| *k)
                else {
                    continue;
                };
                let next_target = states[s_prev].shift_goto_map_nonterm[next_idx].1;
                if next_target.fold != FoldAction::None
                    || (require_next_push && !next_target.push)
                    || next_target.state == s_r
                {
                    continue;
                }
                if !valid_next_subset_of_la(states, next_target.state, s_r) {
                    continue;
                }
                states[s_prev].shift_goto_map_nonterm[entry_idx].1 =
                    IntermediateShift::with_fold(next_target.state, rewritten_push, fold_action);
            }

            let term_len = states[s_prev].shift_goto_map_term.len();
            for entry_idx in 0..term_len {
                let (term, orig_target) = states[s_prev].shift_goto_map_term[entry_idx];
                if orig_target.fold != FoldAction::None
                    || !matches!(term, TerminalSymbol::Terminal(_))
                {
                    continue;
                }
                let s_r = orig_target.state;
                let (nonterm_idx, require_next_push, rewritten_push, fold_action) =
                    match candidates[s_r] {
                        Some(PatternFoldCandidate::Init {
                            rule_id,
                            nonterm_idx,
                            elem_symbol,
                        }) => {
                            if !orig_target.push
                                || self.symbol_data_key(Symbol::Terminal(term))
                                    != self.symbol_data_key(elem_symbol)
                            {
                                continue;
                            }
                            (nonterm_idx, true, true, FoldAction::Init { rule: rule_id })
                        }
                        Some(PatternFoldCandidate::InitEmpty {
                            rule_id,
                            nonterm_idx,
                        }) => (
                            nonterm_idx,
                            false,
                            false,
                            FoldAction::InitEmpty { rule: rule_id },
                        ),
                        _ => continue,
                    };
                let Ok(next_idx) = states[s_prev]
                    .shift_goto_map_nonterm
                    .binary_search_by_key(&nonterm_idx, |(k, _)| *k)
                else {
                    continue;
                };
                let next_target = states[s_prev].shift_goto_map_nonterm[next_idx].1;
                if next_target.fold != FoldAction::None
                    || (require_next_push && !next_target.push)
                    || next_target.state == s_r
                {
                    continue;
                }
                if !valid_next_subset_of_la(states, next_target.state, s_r) {
                    continue;
                }
                states[s_prev].shift_goto_map_term[entry_idx].1 =
                    IntermediateShift::with_fold(next_target.state, rewritten_push, fold_action);
            }
        }
    }

    pub(super) fn rule_token_data_observed(
        &self,
        rule: &crate::nonterminal_info::Rule,
        token_idx: usize,
    ) -> bool {
        let token = &rule.tokens[token_idx];
        if let Some(&first_chain) = token.reduce_action_chains.first() {
            return self.custom_reduce_actions[first_chain].input_type.is_some();
        }
        if rule.reduce_action_contains_ident(&format!("__rustylr_data_{}", token_idx)) {
            return true;
        }
        token
            .mapto
            .as_ref()
            .is_some_and(|mapto| rule.reduce_action_contains_ident(mapto.value().as_str()))
    }

    pub fn build_grammar(
        &mut self,
    ) -> rusty_lr_core::builder::DiagnosticCollector<TerminalSymbol<TerminalClass>> {
        let augmented_idx = *self.nonterminals_index.get(utils::AUGMENTED_NAME).unwrap();
        let mut collector = rusty_lr_core::builder::DiagnosticCollector::new(true);
        let states = if self.lalr {
            self.builder.build_lalr(augmented_idx, &mut collector)
        } else {
            self.builder.build(augmented_idx, &mut collector)
        };
        let states = match states {
            Ok(states) => states.states,
            Err(err) => {
                unreachable!("Error building grammar: {:?}", err);
            }
        };
        let mut states: Vec<
            rusty_lr_core::parser::state::IntermediateState<TerminalSymbol<TerminalClass>, usize>,
        > = states.into_iter().map(Into::into).collect();

        // Populate terminal shift push flags before state-level optimizations so bypass/folding
        // passes can inspect and refine `push` without being overwritten later.
        // When optimization is enabled, compute `push` per `(state, terminal)` from the items in
        // `state.ruleset` whose dot precedes that terminal, avoiding pushing values in states
        // where no applicable production observes that terminal's semantic data.
        for state in &mut states {
            for (term, shift_target) in &mut state.shift_goto_map_term {
                if let TerminalSymbol::Terminal(term_class) = *term {
                    if !self.terminal_classes[term_class].data_used {
                        shift_target.push = false;
                    } else if !self.optimize {
                        shift_target.push = true;
                    } else {
                        let expected_sym = Symbol::Terminal(TerminalSymbol::Terminal(term_class));
                        let mut observed = false;
                        for item in &state.ruleset {
                            let Some((nonterm, local_rule_id)) =
                                self.get_rule_by_id(item.production_idx)
                            else {
                                continue;
                            };
                            let rule = &nonterm.rules[local_rule_id];
                            if rule
                                .tokens
                                .get(item.dot)
                                .is_some_and(|t| t.symbol == expected_sym)
                                && self.rule_token_data_observed(rule, item.dot)
                            {
                                observed = true;
                                break;
                            }
                        }
                        shift_target.push = observed;
                    }
                }
            }
        }

        if self.optimize {
            // Identify states that only perform a single reduction of a single-token rule.
            // These are candidates for optimization.
            let mut reduce_states: Vec<_> = Vec::with_capacity(states.len());
            for state in states.iter() {
                if !state.shift_goto_map_term.is_empty() || !state.shift_goto_map_nonterm.is_empty()
                {
                    // this state is not a reduce state
                    reduce_states.push(None);
                    continue;
                }

                let rules = state
                    .reduce_map
                    .iter()
                    .map(|(_, r)| r)
                    .collect::<BTreeSet<_>>();

                if rules.len() != 1 {
                    reduce_states.push(None);
                    continue;
                }
                let rule_set = rules.into_iter().next().unwrap();
                if rule_set.len() != 1 {
                    reduce_states.push(None);
                    continue;
                }
                let rule = rule_set[0];
                let (nonterm, local_rule_id) = self.get_rule_by_id(rule).unwrap();
                if nonterm.rules[local_rule_id].tokens.len() != 1 {
                    reduce_states.push(None);
                    continue;
                }

                let nonterm_idx = self.nonterminals_index[nonterm.name.value().as_str()];
                reduce_states.push(Some((nonterm_idx, local_rule_id)));
            }

            // Iteratively optimize the state machine by bypassing the reduce-only states identified above.
            // This continues until no more optimizations can be made.
            loop {
                let mut changed = false;

                for state in &mut states {
                    // Optimize shift-on-terminal transitions.
                    for (_, next_state) in &mut state.shift_goto_map_term {
                        if let Some((nonterm_idx, rule_local_id)) = reduce_states[next_state.state]
                        {
                            let rule = &self.nonterminals[nonterm_idx].rules[rule_local_id];
                            if let Some(push) =
                                self.reduce_only_state_bypass_push(nonterm_idx, rule)
                            {
                                let idx = state
                                    .shift_goto_map_nonterm
                                    .iter()
                                    .position(|(nt, _)| *nt == nonterm_idx)
                                    .unwrap();
                                let ns = state.shift_goto_map_nonterm[idx].1;
                                next_state.state = ns.state;
                                next_state.push = push;
                                changed = true;
                            }
                        }
                    }

                    // Optimize shift-on-nonterminal transitions.
                    for i in 0..state.shift_goto_map_nonterm.len() {
                        let next_state = state.shift_goto_map_nonterm[i].1;
                        if let Some((nonterm_idx, rule_local_id)) = reduce_states[next_state.state]
                        {
                            let rule = &self.nonterminals[nonterm_idx].rules[rule_local_id];
                            if let Some(push) =
                                self.reduce_only_state_bypass_push(nonterm_idx, rule)
                            {
                                let idx = state
                                    .shift_goto_map_nonterm
                                    .iter()
                                    .position(|(nt, _)| *nt == nonterm_idx)
                                    .unwrap();
                                let ns = state.shift_goto_map_nonterm[idx].1;
                                state.shift_goto_map_nonterm[i].1.state = ns.state;
                                state.shift_goto_map_nonterm[i].1.push = push;
                                changed = true;
                            }
                        }
                    }
                }

                if !changed {
                    break;
                }
            }

            // In deterministic mode, fold unambiguous auto-generated pure pattern reduce-only
            // states directly into their incoming shift/goto transitions.
            if !self.glr {
                self.fold_pattern_reduce_states(&mut states);
            }
        }

        // Identify all reachable states starting from the initial state (state 0).
        let mut states_used = vec![false; states.len()];
        let mut ping = vec![0];
        states_used[0] = true;
        let mut pong = Vec::new();
        while !ping.is_empty() {
            pong.clear();
            for &p in &ping {
                let s = &states[p];

                for next_state in s
                    .shift_goto_map_term
                    .iter()
                    .map(|(_, v)| v.state)
                    .chain(s.shift_goto_map_nonterm.iter().map(|(_, v)| v.state))
                {
                    if !states_used[next_state] {
                        states_used[next_state] = true;
                        pong.push(next_state);
                    }
                }
            }
            std::mem::swap(&mut ping, &mut pong);
        }

        // Remove unreachable states and remap state indices.
        let mut state_remap = Vec::with_capacity(states.len());
        let mut new_states = Vec::with_capacity(states.len());
        for (i, state) in states.into_iter().enumerate() {
            state_remap.push(new_states.len());
            if states_used[i] {
                new_states.push(state);
            }
        }
        for state in &mut new_states {
            for (_, next_state) in &mut state.shift_goto_map_term {
                debug_assert!(states_used[next_state.state]);
                next_state.state = state_remap[next_state.state];
            }
            for (_, next_state) in &mut state.shift_goto_map_nonterm {
                debug_assert!(states_used[next_state.state]);
                next_state.state = state_remap[next_state.state];
            }
        }

        // check for unused production rules
        let mut rules_used = vec![false; self.builder.rules.len()];
        for state in &new_states {
            for rules in state.reduce_map.iter().map(|(_, r)| r) {
                for &rule in rules {
                    rules_used[rule] = true;
                }
            }
        }
        let mut i = 0;
        for nonterm in &mut self.nonterminals {
            for rule in &mut nonterm.rules {
                rule.is_used = rules_used[i];
                i += 1;
            }
        }

        if self.optimize {
            new_states = Self::compress_linear_shift_chains(new_states);
        }
        self.states = new_states;

        // Resolve runtime table layout across three tiers using host-independent size estimates.
        // Tier 1 vs Tier 2 compares only the hot lookup arrays (`term_actions`, `nonterm_goto`,
        // and `DenseRowMeta`) because cold metadata (`term_keys`, `nonterm_keys`, `rules`, folds,
        // chains) is identical between `DirectDenseTables` and `DenseFlatTables`:
        // - Tier 1 (`DirectDenseTables`): 2D flat arrays indexed by `state * STRIDE + symbol` with
        //   compile-time constant strides (1 load, 0 extra metadata/span branches). Selected when
        //   the hot 2D lookup arrays fit within the conservative cross-machine L1d ceiling (32 KiB,
        //   matching the smallest modern desktop/server/mobile L1d) and do not bloat more than 2x
        //   over row-local span-compressed `DenseFlatTables` (or unconditionally under 8 KiB).
        // - Tier 2 (`DenseFlatTables`): Row-local span-compressed dense arrays (`min..=max`) for
        //   medium dense grammars above the 2D ceiling or bloat cap (selected in `Auto` when
        //   `total_dense_size <= dense_limit` or the dense/sparse ratio is below 2.5x).
        // - Tier 3 (`SparseFlatTables`): Sorted per-row sparse slices with compact `#[repr(u8/u16)]`
        //   symbol keys for large sparse grammars.
        const DIRECT_DENSE_UNCONDITIONAL_LIMIT: usize = 8_192;
        const DIRECT_DENSE_CACHE_CEILING: usize = 32_768;

        self.resolved_layout = match self.layout {
            TableLayout::Sparse => ResolvedTableLayout::SparseFlat,
            TableLayout::Dense | TableLayout::Auto => {
                let mut dense_action_slots = 0usize;
                let mut dense_goto_slots = 0usize;
                let mut sparse_action_entries = 0usize;
                let mut sparse_goto_entries = 0usize;
                let mut shift_key_entries = 0usize;
                let mut max_reduce_rules = 1usize;

                let term_to_usize = |term: TerminalSymbol<TerminalClass>| -> usize {
                    match term {
                        TerminalSymbol::Terminal(t) => t,
                        TerminalSymbol::Error => self.terminal_classes.len(),
                        TerminalSymbol::Eof => self.terminal_classes.len() + 1,
                        TerminalSymbol::VirtualStart(i) => {
                            self.terminal_classes.len() + 2 + i as usize
                        }
                    }
                };

                for state in &self.states {
                    for (_, rules) in &state.reduce_map {
                        max_reduce_rules = max_reduce_rules.max(rules.len());
                    }

                    // DenseFlatTables stores one terminal action row built from the union of shift and reduce keys.
                    // Count that union rather than charging shifts and reduces as independent tables.
                    let mut shift_terms = state
                        .shift_goto_map_term
                        .iter()
                        .map(|(term, _)| term_to_usize(*term));
                    let mut reduce_terms = state
                        .reduce_map
                        .iter()
                        .map(|(term, _)| term_to_usize(*term));
                    let first_shift = shift_terms.next();
                    let first_reduce = reduce_terms.next();
                    let term_min = first_shift.into_iter().chain(first_reduce).min();
                    let term_max = state
                        .shift_goto_map_term
                        .last()
                        .map(|(term, _)| term_to_usize(*term))
                        .into_iter()
                        .chain(
                            state
                                .reduce_map
                                .last()
                                .map(|(term, _)| term_to_usize(*term)),
                        )
                        .max();
                    dense_action_slots += match (term_min, term_max) {
                        (Some(min), Some(max)) => max - min + 1,
                        _ => 0,
                    };

                    let mut shift_iter = state
                        .shift_goto_map_term
                        .iter()
                        .map(|(term, _)| term_to_usize(*term));
                    let mut reduce_iter = state
                        .reduce_map
                        .iter()
                        .map(|(term, _)| term_to_usize(*term));
                    let mut shift_next = shift_iter.next();
                    let mut reduce_next = reduce_iter.next();
                    while shift_next.is_some() || reduce_next.is_some() {
                        match (shift_next, reduce_next) {
                            (Some(shift), Some(reduce)) if shift == reduce => {
                                sparse_action_entries += 1;
                                shift_next = shift_iter.next();
                                reduce_next = reduce_iter.next();
                            }
                            (Some(shift), Some(reduce)) if shift < reduce => {
                                sparse_action_entries += 1;
                                shift_next = shift_iter.next();
                            }
                            (Some(_), Some(_)) => {
                                sparse_action_entries += 1;
                                reduce_next = reduce_iter.next();
                            }
                            (Some(_), None) => {
                                sparse_action_entries += 1;
                                shift_next = shift_iter.next();
                            }
                            (None, Some(_)) => {
                                sparse_action_entries += 1;
                                reduce_next = reduce_iter.next();
                            }
                            (None, None) => unreachable!(),
                        }
                    }

                    // DenseFlatTables and DirectDenseTables keep shift-capable terminal keys for expected-token reporting.
                    shift_key_entries += state.shift_goto_map_term.len();

                    // Non-terminal transitions
                    let nonterm_span = if !state.shift_goto_map_nonterm.is_empty() {
                        let min = state.shift_goto_map_nonterm.first().unwrap().0;
                        let max = state.shift_goto_map_nonterm.last().unwrap().0;
                        max - min + 1
                    } else {
                        0
                    };
                    let nonterm_count = state.shift_goto_map_nonterm.len();
                    dense_goto_slots += nonterm_span;
                    sparse_goto_entries += nonterm_count;
                }

                let align_up = |size: usize, align: usize| -> usize {
                    let rem = size % align;
                    if rem == 0 { size } else { size + (align - rem) }
                };
                let index_bytes = |count: usize| -> usize {
                    if count <= u8::MAX as usize {
                        1
                    } else if count <= u16::MAX as usize {
                        2
                    } else if count <= u32::MAX as usize {
                        4
                    } else {
                        8
                    }
                };
                let compact_repr_bytes = |variants: usize| -> usize {
                    if variants <= (u8::MAX as usize) + 1 {
                        1
                    } else if variants <= (u16::MAX as usize) + 1 {
                        2
                    } else if variants <= (u32::MAX as usize) + 1 {
                        4
                    } else {
                        8
                    }
                };

                let state_count = self.states.len();
                let term_stride = self.terminal_classes.len() + 2 + self.start_rule_names.len();
                let nonterm_stride = self.nonterminals.len();

                let state_index_bytes = index_bytes(state_count);
                let rule_index_bytes = index_bytes(self.builder.rules.len());
                let shift_target_bytes = state_index_bytes * 2;
                let (rule_container_bytes, rule_container_align) =
                    if self.glr && max_reduce_rules > 1 {
                        let align = rule_index_bytes.max(4);
                        (
                            align_up(
                                rule_index_bytes
                                    .saturating_mul(max_reduce_rules)
                                    .saturating_add(4),
                                align,
                            ),
                            align,
                        )
                    } else {
                        (rule_index_bytes, rule_index_bytes)
                    };
                let dense_action_align = state_index_bytes.max(rule_container_align).max(2);
                let dense_action_slot_bytes = align_up(
                    shift_target_bytes
                        .saturating_add(rule_container_bytes)
                        .saturating_add(1),
                    dense_action_align,
                );
                let dense_goto_slot_bytes = state_index_bytes * 2;

                let sparse_term_key_bytes = compact_repr_bytes(term_stride);
                let sparse_nonterm_key_bytes = compact_repr_bytes(nonterm_stride);
                let sparse_action_entry_bytes = align_up(
                    sparse_term_key_bytes.saturating_add(dense_action_slot_bytes),
                    dense_action_align.max(sparse_term_key_bytes),
                );
                let sparse_goto_entry_bytes = align_up(
                    sparse_nonterm_key_bytes.saturating_add(dense_goto_slot_bytes),
                    state_index_bytes.max(sparse_nonterm_key_bytes),
                );

                // Fixed 64-bit baseline for cold metadata/key tables so layout selection is
                // deterministic across host architectures (e.g., x86-64 vs wasm32).
                const COLD_USIZE_BYTES: usize = 8;
                let dense_row_meta_bytes = state_count.saturating_mul(16); // term + nonterm DenseRowMeta
                let sparse_row_meta_bytes = state_count.saturating_mul(16); // term + nonterm SparseRowMeta

                let direct_2d_hot_bytes = state_count.saturating_mul(
                    term_stride
                        .saturating_mul(dense_action_slot_bytes)
                        .saturating_add(nonterm_stride.saturating_mul(dense_goto_slot_bytes)),
                );
                let dense_flat_hot_bytes = dense_row_meta_bytes
                    .saturating_add(dense_action_slots.saturating_mul(dense_action_slot_bytes))
                    .saturating_add(dense_goto_slots.saturating_mul(dense_goto_slot_bytes));

                let direct_unconditional = match self.layout {
                    TableLayout::Dense => DIRECT_DENSE_UNCONDITIONAL_LIMIT,
                    TableLayout::Auto => DIRECT_DENSE_UNCONDITIONAL_LIMIT.min(self.dense_limit),
                    TableLayout::Sparse => unreachable!(),
                };
                let direct_ceiling = match self.layout {
                    TableLayout::Dense => DIRECT_DENSE_CACHE_CEILING,
                    TableLayout::Auto => DIRECT_DENSE_CACHE_CEILING.min(self.dense_limit),
                    TableLayout::Sparse => unreachable!(),
                };
                let use_direct_dense = direct_2d_hot_bytes <= direct_unconditional
                    || (direct_2d_hot_bytes <= direct_ceiling
                        && direct_2d_hot_bytes <= dense_flat_hot_bytes.saturating_mul(2));

                if use_direct_dense {
                    ResolvedTableLayout::DirectDense
                } else if matches!(self.layout, TableLayout::Dense) {
                    ResolvedTableLayout::DenseFlat
                } else {
                    let cold_dense_keys_bytes = (state_count.saturating_add(1))
                        .saturating_mul(COLD_USIZE_BYTES * 2)
                        .saturating_add(
                            shift_key_entries
                                .saturating_add(sparse_goto_entries)
                                .saturating_mul(COLD_USIZE_BYTES),
                        );
                    let total_dense_size =
                        dense_flat_hot_bytes.saturating_add(cold_dense_keys_bytes);
                    let total_sparse_size = sparse_row_meta_bytes
                        .saturating_add(
                            sparse_action_entries.saturating_mul(sparse_action_entry_bytes),
                        )
                        .saturating_add(
                            sparse_goto_entries.saturating_mul(sparse_goto_entry_bytes),
                        );

                    if total_dense_size <= self.dense_limit
                        || (total_sparse_size > 0
                            && (total_dense_size as f64 / total_sparse_size as f64) < 2.5)
                    {
                        ResolvedTableLayout::DenseFlat
                    } else {
                        ResolvedTableLayout::SparseFlat
                    }
                }
            }
        };

        // Collect conflict diagnostics and populate the `self.infos` diagnostics list.

        // 1. Collect resolved reduce-reduce conflicts (resolved via precedence/dprec declarations).
        for (max_priority, reduce_rules, deleted_rules) in &collector.reduce_reduce_resolved {
            let rr_key = (reduce_rules.clone(), deleted_rules.clone());
            let terms = collector
                .reduce_reduce_resolved_terms
                .get(&rr_key)
                .map(|t| t.iter().copied().collect())
                .unwrap_or_default();
            let counterexamples = collector
                .reduce_reduce_resolved_counterexamples
                .get(&rr_key)
                .cloned()
                .unwrap_or_default();
            self.infos.push(Info::ReduceReduceConflictResolved {
                max_priority: *max_priority,
                terms,
                reduce_rules: reduce_rules.iter().copied().collect(),
                deleted_rules: deleted_rules.iter().copied().collect(),
                counterexamples,
            });
        }

        // 2. Collect resolved shift-reduce conflicts where shift was chosen (resolved via precedence/associativity).
        for ((term, shift_rules), (shift_prec, reduce_rules)) in
            &collector.shift_reduce_resolved_shift
        {
            let shift_rule_indices = shift_rules
                .iter()
                .map(|sr| sr.production_idx)
                .collect::<Vec<_>>();
            let reduce_rule_pairs = reduce_rules
                .iter()
                .map(|(&r, &p)| (r, p))
                .collect::<Vec<_>>();
            let counterexamples = collector
                .shift_reduce_resolved_shift_counterexamples
                .get(&(*term, shift_rules.clone()))
                .cloned()
                .unwrap_or_default();
            self.infos.push(Info::ShiftReduceConflictResolvedShift {
                term: *term,
                shift_prec: *shift_prec,
                shift_rules: shift_rule_indices,
                reduce_rules: reduce_rule_pairs,
                counterexamples,
            });
        }

        // 3. Collect resolved shift-reduce conflicts where reduce was chosen (resolved via precedence/associativity).
        for ((term, shift_rules), (shift_prec, reduce_rules)) in
            &collector.shift_reduce_resolved_reduce
        {
            let shift_rule_indices = shift_rules
                .iter()
                .map(|sr| sr.production_idx)
                .collect::<Vec<_>>();
            let reduce_rule_pairs = reduce_rules
                .iter()
                .map(|(&r, &p)| (r, p))
                .collect::<Vec<_>>();
            let counterexamples = collector
                .shift_reduce_resolved_reduce_counterexamples
                .get(&(*term, shift_rules.clone()))
                .cloned()
                .unwrap_or_default();
            self.infos.push(Info::ShiftReduceConflictResolvedReduce {
                term: *term,
                shift_prec: *shift_prec,
                shift_rules: shift_rule_indices,
                reduce_rules: reduce_rule_pairs,
                counterexamples,
            });
        }

        // 4. Collect unresolved conflicts for GLR warning/help notes.
        // In GLR parsers, unresolved conflicts are resolved at runtime, but we still report them for debugging purposes.
        if self.glr {
            // Collect unresolved shift-reduce conflicts with backtraces.
            for ((term, shift_rules, shift_rules_backtrace), reduce_rules) in
                &collector.shift_reduce_conflicts
            {
                let shift_rule_indices = shift_rules
                    .iter()
                    .map(|sr| sr.production_idx)
                    .collect::<Vec<_>>();

                let mut s_backtrace = Vec::new();
                for shift_rule in shift_rules_backtrace {
                    let rule_str = self.builder.rules[shift_rule.production_idx]
                        .rule
                        .clone()
                        .map(
                            |c| self.class_pretty_name_list(c, 5),
                            |nt| self.nonterm_pretty_name(nt),
                        )
                        .into_shifted(shift_rule.dot);
                    s_backtrace.push(format!("\t>>> {rule_str}"));
                }

                let mut r_rules = Vec::new();
                for (&reduce_rule, reduce_rule_backtrace) in reduce_rules {
                    let mut r_backtrace = Vec::new();
                    let name = self.nonterm_pretty_name(self.builder.rules[reduce_rule].rule.lhs);
                    r_backtrace.push(format!("Backtrace for the reduce rule ({name}):"));
                    for shifted_rule in reduce_rule_backtrace {
                        let rule_str = self.builder.rules[shifted_rule.production_idx]
                            .rule
                            .clone()
                            .map(
                                |c| self.class_pretty_name_list(c, 5),
                                |nt| self.nonterm_pretty_name(nt),
                            )
                            .into_shifted(shifted_rule.dot);
                        r_backtrace.push(format!("\t>>> {rule_str}"));
                    }
                    r_rules.push((reduce_rule, r_backtrace));
                }

                let ce_key = (*term, shift_rules.clone());
                let shift_reduce_order = collector
                    .shift_reduce_orders
                    .get(&ce_key)
                    .copied()
                    .unwrap_or(rusty_lr_core::production::ShiftReduceOrder::ReduceFirst);
                let counterexamples = collector
                    .shift_reduce_counterexamples
                    .get(&ce_key)
                    .cloned()
                    .unwrap_or_default();

                self.infos.push(Info::ShiftReduceConflictGLR {
                    term: *term,
                    shift_rules: shift_rule_indices,
                    shift_rules_backtrace: s_backtrace,
                    reduce_rules: r_rules,
                    shift_reduce_order,
                    counterexamples,
                });
            }

            // Collect unresolved reduce-reduce conflicts with backtraces.
            for (reduce_rules, reduce_terms) in &collector.reduce_reduce_conflicts {
                let mut r_rules = Vec::new();
                let reduce_rule_ids: Vec<usize> = reduce_rules.iter().map(|(r, _)| *r).collect();
                for &(reduce_rule, ref reduce_rule_from) in reduce_rules {
                    let mut r_backtrace = Vec::new();
                    let name = self.nonterm_pretty_name(self.builder.rules[reduce_rule].rule.lhs);
                    r_backtrace.push(format!("Backtrace for the reduce rule ({name}):"));
                    for shifted_rule in reduce_rule_from {
                        let rule_str = self.builder.rules[shifted_rule.production_idx]
                            .rule
                            .clone()
                            .map(
                                |c| self.class_pretty_name_list(c, 5),
                                |nt| self.nonterm_pretty_name(nt),
                            )
                            .into_shifted(shifted_rule.dot);
                        r_backtrace.push(format!("\t>>> {rule_str}"));
                    }
                    r_rules.push((reduce_rule, r_backtrace));
                }

                let counterexamples = collector
                    .reduce_reduce_counterexamples
                    .get(&reduce_rule_ids)
                    .cloned()
                    .unwrap_or_default();

                self.infos.push(Info::ReduceReduceConflictGLR {
                    terms: reduce_terms.iter().cloned().collect(),
                    reduce_rules: r_rules,
                    counterexamples,
                });
            }
        }

        collector
    }

    /// Compress maximal acyclic chains of linear terminal-shift states
    /// (`s_1 --c1--> s_2 --c2--> ... --ck--> s_end`, `k >= 2`) into a single chain state `s_1`.
    fn compress_linear_shift_chains(
        mut states: Vec<
            rusty_lr_core::parser::state::IntermediateState<TerminalSymbol<TerminalClass>, usize>,
        >,
    ) -> Vec<rusty_lr_core::parser::state::IntermediateState<TerminalSymbol<TerminalClass>, usize>>
    {
        let n = states.len();
        if n <= 2 {
            return states;
        }

        let mut in_degree = vec![0usize; n];
        for state in &states {
            for &(_, target) in &state.shift_goto_map_term {
                in_degree[target.state] += 1;
            }
            for &(_, target) in &state.shift_goto_map_nonterm {
                in_degree[target.state] += 1;
            }
        }

        // States entered directly from state 0 via `VirtualStart` remain normal states so
        // `init_start_branch` stays untouched.
        let mut virtual_start_targets = vec![false; n];
        for &(_, target) in &states[0].shift_goto_map_term {
            virtual_start_targets[target.state] = true;
        }

        let is_linear: Vec<bool> = (0..n)
            .map(|s| {
                if s == 0 || virtual_start_targets[s] {
                    return false;
                }
                let st = &states[s];
                if st.shift_goto_map_term.len() != 1
                    || !st.shift_goto_map_nonterm.is_empty()
                    || !st.reduce_map.is_empty()
                {
                    return false;
                }
                let (term, target) = st.shift_goto_map_term[0];
                // Excluding `Error`, `Eof`, and `VirtualStart` (together with empty `reduce_map`)
                // guarantees chain states never accept `ERROR` or `EOF`, so panic-mode unwinding
                // always pops strictly past any active chain before stopping.
                // Also exclude transitions carrying a `FoldAction`, since `IntermediateChain`
                // steps do not carry fold metadata.
                matches!(term, TerminalSymbol::Terminal(_))
                    && target.state != s
                    && target.fold == rusty_lr_core::parser::table::FoldAction::None
            })
            .collect();

        // A linear node with `in_degree == 1` whose unique predecessor is also linear will be
        // absorbed as an interior node of its predecessor's chain (unless it belongs to a pure
        // cycle of `in_degree == 1` linear nodes).
        let mut has_linear_pred = vec![false; n];
        for s in 0..n {
            if is_linear[s] {
                let next = states[s].shift_goto_map_term[0].1.state;
                if is_linear[next] && in_degree[next] == 1 {
                    has_linear_pred[next] = true;
                }
            }
        }

        let mut visited = vec![false; n];
        let mut dropped = vec![false; n];
        let mut chains_to_apply: Vec<(usize, Vec<(TerminalSymbol<TerminalClass>, bool)>, usize)> =
            Vec::new();

        let collect_chain = |start: usize,
                             visited: &mut [bool],
                             dropped: &mut [bool],
                             chains_to_apply: &mut Vec<(
            usize,
            Vec<(TerminalSymbol<TerminalClass>, bool)>,
            usize,
        )>| {
            let mut chain_nodes = vec![start];
            visited[start] = true;
            let mut cur = start;
            loop {
                let next = states[cur].shift_goto_map_term[0].1.state;
                if !is_linear[next]
                    || in_degree[next] != 1
                    || visited[next]
                    || chain_nodes.len() >= u16::MAX as usize
                {
                    break;
                }
                visited[next] = true;
                chain_nodes.push(next);
                cur = next;
            }
            if chain_nodes.len() >= 2 {
                let target = states[*chain_nodes.last().unwrap()].shift_goto_map_term[0]
                    .1
                    .state;
                let steps = chain_nodes
                    .iter()
                    .map(|&s| {
                        let (term, t) = states[s].shift_goto_map_term[0];
                        (term, t.push)
                    })
                    .collect();
                for &interior in &chain_nodes[1..] {
                    dropped[interior] = true;
                }
                chains_to_apply.push((start, steps, target));
            }
        };

        // Pass 1: start from maximal acyclic chain heads.
        for s in 0..n {
            if is_linear[s] && !has_linear_pred[s] && !visited[s] {
                collect_chain(s, &mut visited, &mut dropped, &mut chains_to_apply);
            }
        }

        // Pass 2: guard against pure cycles of `in_degree == 1` linear nodes (or chains split at
        // the `u16::MAX` step bound).
        for s in 0..n {
            if is_linear[s] && !visited[s] {
                collect_chain(s, &mut visited, &mut dropped, &mut chains_to_apply);
            }
        }

        if chains_to_apply.is_empty() {
            return states;
        }

        for (head, steps, target) in chains_to_apply {
            states[head].shift_goto_map_term.clear();
            states[head].chain =
                Some(rusty_lr_core::parser::state::IntermediateChain { steps, target });
        }

        // Compact surviving states and remap all state indices (including chain targets).
        let mut state_remap = Vec::with_capacity(n);
        let mut new_states = Vec::with_capacity(n);
        for (i, state) in states.into_iter().enumerate() {
            state_remap.push(new_states.len());
            if !dropped[i] {
                new_states.push(state);
            }
        }
        for state in &mut new_states {
            for (_, next_state) in &mut state.shift_goto_map_term {
                debug_assert!(!dropped[next_state.state]);
                next_state.state = state_remap[next_state.state];
            }
            for (_, next_state) in &mut state.shift_goto_map_nonterm {
                debug_assert!(!dropped[next_state.state]);
                next_state.state = state_remap[next_state.state];
            }
            if let Some(chain) = &mut state.chain {
                debug_assert!(!dropped[chain.target]);
                chain.target = state_remap[chain.target];
            }
        }

        new_states
    }
}
