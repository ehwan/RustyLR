use proc_macro2::TokenStream;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::hash::HashMap;
use rusty_lr_core::production::Precedence;
use std::collections::BTreeSet;

use crate::error::Info;
use crate::error::ParseError;
use crate::error::Warning;
use crate::nonterminal_info::CustomReduceAction;
use crate::nonterminal_info::NonTerminalInfo;
use crate::parser::args::IdentOrLiteral;
use crate::parser::args::TableLayout;
use crate::parser::location::Located;
use crate::rangeresolver::RangeResolver;
use crate::terminal_info::TerminalInfo;
use crate::terminal_info::TerminalName;
use crate::utils;

mod diagnostics;
mod emit;
mod input;
mod layout;
mod normalize;
mod optimize;
pub mod rendered_diagnostics;
mod safety;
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

    /// Generated nonterminals verified against both GLR automata before folding.
    pub(super) glr_foldable: std::collections::BTreeSet<usize>,
    pub(super) custom_location: bool,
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
        self.validate_starts()?;
        // Always normalize optional self-loops, even when repetition optimization is disabled.
        self.normalize_glr_rules()?;
        let mut builder = self.create_builder_from_current_rules();
        // GLR normalization already validates its final table. In deterministic
        // mode precedence can leave a cyclic reduction as the *only* action.
        if !self.glr && self.needs_cycle_check() {
            let aug = self.nonterminals_index[utils::AUGMENTED_NAME];
            let mut collector = rusty_lr_core::builder::DiagnosticCollector::new(false);
            let table = if self.lalr {
                builder.build_lalr(aug, &mut collector)
            } else {
                builder.build(aug, &mut collector)
            };
            let table = table.map_err(|err| self.table_error(err))?;
            if let Some(err) = self.reduction_cycle(&table.states) {
                return Err(err);
            }
        }
        Ok(builder)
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
        let states: Vec<
            rusty_lr_core::parser::state::IntermediateState<TerminalSymbol<TerminalClass>, usize>,
        > = states.into_iter().map(Into::into).collect();

        self.states = self.optimize_states(states);
        self.resolved_layout = self.resolve_table_layout();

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
                    coverage: collector
                        .shift_reduce_coverage
                        .get(&ce_key)
                        .copied()
                        .unwrap_or_default(),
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
                    coverage: collector
                        .reduce_reduce_coverage
                        .get(&reduce_rule_ids)
                        .copied()
                        .unwrap_or_default(),
                    terms: reduce_terms.iter().cloned().collect(),
                    reduce_rules: r_rules,
                    counterexamples,
                });
            }
        }

        collector
    }
}
