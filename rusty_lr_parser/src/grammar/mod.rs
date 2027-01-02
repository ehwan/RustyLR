use proc_macro2::TokenStream;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::hash::HashMap;
use rusty_lr_core::parser::state::IntermediateState;
use rusty_lr_core::production::Precedence;
use std::collections::{BTreeMap, BTreeSet};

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

#[cfg(feature = "playground-bindings")]
pub(crate) mod bindings;
#[cfg(feature = "playground-bindings")]
#[doc(hidden)]
pub use bindings::{ListOperand, SyntaxRule};
#[cfg(feature = "certificate-data")]
mod certificate;
mod diagnostics;
mod emit;
#[cfg(feature = "verification")]
mod grammar_input;
mod input;
mod layout;
mod normalize;
mod optimize;
pub mod rendered_diagnostics;
mod safety;
mod source_warnings;
mod substitution;
mod table_warnings;
#[cfg(test)]
mod tests;
mod type_inference;
#[cfg(feature = "verification")]
mod verification;
pub use input::ParsedGrammar;
#[cfg(feature = "verification")]
pub use verification::VerificationRequirements;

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
type StateRow = IntermediateState<TerminalSymbol<TerminalClass>, usize>;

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

pub(crate) struct Merge {
    location: crate::parser::location::Location,
    action: TokenStream,
    // The action still needs the value even when all parents discard it.
    local_only: bool,
}

/// Generator decisions relevant to folding a list after reducing an item.
/// See [Grammar::list_fold_plan]. Eligibility alone does not establish
/// whether a particular stack or execution path can perform the fold.
pub struct ListFoldPlan {
    /// Planned action by production ID, excluding terminal shift folds.
    pub rules: Vec<rusty_lr_core::parser::table::FoldAction>,
    /// The generated parser has packed direct lookup tables.
    pub direct: bool,
    /// Some final action cell still contains multiple actions.
    pub has_conflicts: bool,
    /// The grammar declares at least one merge action.
    pub has_merges: bool,
    /// The grammar uses the default no-op location type.
    pub default_location: bool,
}

/// A single parser state and its neighbors in the same table.
/// All indices, including transition targets, refer to that table.
pub struct StateDetails {
    pub state: IntermediateState<TerminalSymbol<TerminalClass>, usize>,
    /// States with a shift, goto or shift chain leading to this state.
    pub from_states: Vec<usize>,
    /// Other states with the same LR(0) items.
    pub similar_states: Vec<usize>,
}

impl StateDetails {
    /// Inspect one row without retaining the rest of the table.
    pub fn inspect(
        states: &[IntermediateState<TerminalSymbol<TerminalClass>, usize>],
        index: usize,
    ) -> Option<Self> {
        let state = states.get(index)?;
        let mut from_states = Vec::new();
        let mut similar_states = Vec::new();
        for (i, other) in states.iter().enumerate() {
            if other
                .shift_goto_map_term
                .iter()
                .any(|(_, t)| t.state == index)
                || other
                    .shift_goto_map_nonterm
                    .iter()
                    .any(|(_, t)| t.state == index)
                || other.chain.as_ref().is_some_and(|c| c.target == index)
            {
                from_states.push(i);
            }
            if i != index && state.ruleset == other.ruleset {
                similar_states.push(i);
            }
        }
        Some(Self {
            state: state.clone(),
            from_states,
            similar_states,
        })
    }
}

pub struct Grammar {
    /// %moduleprefix, "rusty_lr" for normal use
    pub(crate) module_prefix: TokenStream,

    /// %tokentype
    pub(crate) token_typename: TokenStream,
    pub(crate) is_tokentype_boxed: bool,

    pub(crate) merges: HashMap<String, Merge>,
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
    #[cfg(feature = "playground-bindings")]
    track_bindings: bool,
    #[cfg(feature = "playground-bindings")]
    analysis_indices: Vec<usize>,
    // A sparse syntax observer of the bypass pass, before state numbering
    // changes. No row is consulted to choose an action in the inspector.
    #[cfg(feature = "playground-bindings")]
    syntax_edges:
        Vec<BTreeMap<rusty_lr_core::Symbol<TerminalSymbol<usize>, usize>, (usize, Vec<usize>)>>,
    /// ident - index map for non-terminals
    pub nonterminals_index: HashMap<String, usize>,

    pub deny_conflicts: bool,
    pub deny_ambiguity: bool,

    /// if %tokentype is `char` or `u8`
    pub is_char: bool,
    pub is_u8: bool,

    /// Whether grammar and table optimization passes are enabled.
    /// This is false when `%optimize none;` is used.
    pub optimize: bool,
    pub optimization: crate::Optimization,
    pub builder: rusty_lr_core::builder::Grammar<TerminalSymbol<TerminalClass>, usize>,
    /// Final states used by the generated parser.
    pub states: Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>>,
    // Relative to the ordinary minimized table, after chain compression.
    lookahead_savings: usize,
    // Evidence for real tokens already handled by conflict or recovery
    // planning. No extra dispatch is emitted for these cells.
    lookahead_guards: BTreeSet<(usize, usize)>,
    class_continuations: Option<emit::continuations::ClassPlan>,
    shift_block: Option<layout::ShiftBlock>,
    /// Feature unification can compile verification into unrelated generators.
    /// Only the caller building this grammar may request evidence.
    #[cfg(feature = "verification")]
    verifier: Option<std::path::PathBuf>,
    #[cfg(feature = "verification")]
    grammar_input: Option<grammar_input::GrammarInput>,
    /// Evidence retained only for the requested grammar.
    #[cfg(feature = "verification")]
    evidence: std::cell::RefCell<Vec<serde_json::Value>>,
    /// Checked translations in application order for the most recent table build.
    /// Each output is the next certificate's input or [`Self::states`] for the last pass.
    #[cfg(feature = "verification")]
    state_certificates: Vec<verification::StateCertificate>,
    /// Requested conflict analysis row, or `None` if absent or not requested.
    pub analysis_state: Option<Box<StateDetails>>,
    // A denied conflict anywhere in the grammar prevents CLI inspection.
    // Decide once after grouping instead of scanning all reports per hint.
    can_inspect_states: bool,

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
    // Compression discards the states that explain why a repetition could
    // not be regrouped or folded. Keep one witness category per affected core.
    repetition_barriers: std::collections::BTreeMap<usize, &'static str>,
    /// Only the built-in runtime and location guarantee a no-op location stack.
    pub(super) builtin_location: bool,
    pub(super) custom_location: bool,
    /// type for location
    pub location_typename: TokenStream,

    /// precedence level of error token
    pub error_precedence: Option<usize>,

    /// See `MappedSymbol::reduce_action_chains` for more details.
    /// This is actual body of each reduce action in the chain.
    pub custom_reduce_actions: Vec<CustomSingleReduceAction>,
    /// Type environments captured before liveness and unit elimination.
    action_checks: Vec<emit::ActionCheck>,

    pub span_manager: crate::parser::location::SpanManager,

    pub warnings: Vec<Warning>,
    pub infos: Vec<Info>,
    pub allowed_diagnostics: HashMap<String, Vec<Option<ResolvedAllowTarget>>>,
    // Keep source identity across optional expansion, compaction and merging.
    precedence_sources: HashMap<crate::Location, table_warnings::PrecedenceSource>,
    conflict_exceptions: Vec<table_warnings::ConflictException>,
}

#[derive(Debug, Clone)]
pub enum ResolvedAllowTarget {
    Name(String),
    Terminals(BTreeSet<Terminal>),
}

impl Grammar {
    /// Identifiers that belong to Rust patterns and their local uses in
    /// the source actions. Editors can exclude them from grammar binding
    /// queries before optimization renames or inlines productions.
    #[doc(hidden)]
    pub fn action_local_spans(&self) -> impl Iterator<Item = proc_macro2::Span> + '_ {
        self.nonterminals
            .iter()
            .flat_map(|nt| &nt.rules)
            .filter_map(|r| match &r.reduce_action {
                Some(crate::nonterminal_info::ReduceAction::Custom(a)) => Some(a.local_spans()),
                _ => None,
            })
            .flatten()
            .copied()
    }

    #[cfg(feature = "verification")]
    pub(crate) fn record_certificate(&self, kind: &str, payload: serde_json::Value) {
        self.evidence
            .borrow_mut()
            .push(serde_json::json!([kind, payload]));
    }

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
            if let Some(order) = Self::take_order(nonterm) {
                grammar.add_optional_take(nonterm_id, order);
                continue;
            }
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

    /// The resolver partitions explicit literals into ordered, disjoint
    /// ranges before terminals with equivalent actions are merged.
    fn covers_literal_domain(&self) -> bool {
        let last = if self.is_u8 {
            u8::MAX as u32
        } else if self.is_char {
            char::MAX as u32
        } else {
            // Arbitrary Rust token patterns have no known finite domain.
            return false;
        };
        let mut next = 0;
        for (start, end) in self.range_resolver.scalar_ranges() {
            if start as u32 != next {
                return false;
            }
            // A Rust char cannot be a UTF-16 surrogate.
            next = if end == '\u{d7ff}' {
                0xe000
            } else {
                end as u32 + 1
            };
        }
        next > last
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
                // A merged fallback class can still match explicit ranges.
                // Display only those ranges if the complement is empty.
                use std::borrow::Cow;
                let terminals = if class_idx == self.other_terminal_class_id
                    && class.terminals.len() > 1
                    && self.covers_literal_domain()
                {
                    Cow::Owned(
                        class
                            .terminals
                            .iter()
                            .copied()
                            .filter(|&t| t != self.other_terminal_index)
                            .collect::<Vec<_>>(),
                    )
                } else {
                    Cow::Borrowed(class.terminals.as_slice())
                };
                let len: usize = terminals
                    .iter()
                    .map(|term| self.terminals[*term].name.count())
                    .sum();
                if len == 1 {
                    // Exactly one single-character/token terminal is matched. Print it directly.
                    self.term_pretty_name(terminals[0])
                } else if terminals.len() < max_len {
                    // Matches a range or multiple terminals (less than max_len).
                    // Wrap in brackets `[...]` to clearly signify a character class/set in diagnostics.
                    let f = terminals
                        .iter()
                        .map(|&term| self.term_pretty_name(term))
                        .collect::<Vec<_>>()
                        .join(", ");
                    format!("[{f}]")
                } else {
                    // Matches a large range or set of terminals. Wrap the truncated list in brackets.
                    let first = terminals[0];
                    let second = terminals[1];
                    let last = *terminals.last().unwrap();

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
        // Unoptimized callers can still have a helper with zero productions.
        self.prune_empty_terminal_sets();
        // Always normalize optional self-loops, even when repetition optimization is disabled.
        self.normalize_glr_rules()?;
        Ok(self.create_builder_from_current_rules())
    }

    pub fn build_grammar(&mut self) {
        self.build_grammar_with_analysis_state(None);
    }

    /// Build the runtime table and optionally retain one state from the table
    /// used by conflict diagnostics, after LR construction.
    pub fn build_grammar_with_analysis_state(&mut self, index: Option<usize>) {
        self.build_table(index, None);
    }

    /// Build the same table as [`Self::build_grammar`] and return the lookaheads
    /// with confirmed ambiguity, keyed by index in [`Self::infos`]. Includes
    /// evidence beyond the example display limit. Missing evidence does not
    /// establish that a lookahead is unambiguous.
    pub fn build_grammar_with_ambiguities(
        &mut self,
    ) -> BTreeMap<usize, BTreeSet<TerminalSymbol<TerminalClass>>> {
        let mut confirmed = BTreeMap::new();
        self.build_table(None, Some(&mut confirmed));
        confirmed
    }

    fn build_table(
        &mut self,
        index: Option<usize>,
        mut confirmed: Option<&mut BTreeMap<usize, BTreeSet<TerminalSymbol<TerminalClass>>>>,
    ) {
        #[cfg(feature = "verification")]
        {
            self.state_certificates.clear();
            self.evidence.borrow_mut().retain(|r| r[0] != "early");
        }

        let augmented_idx = *self.nonterminals_index.get(utils::AUGMENTED_NAME).unwrap();
        let mut collector = rusty_lr_core::builder::DiagnosticCollector::new(true);
        #[cfg(feature = "verification")]
        {
            self.builder.ambiguity_evidence = self.verifier.is_some().then(Default::default);
        }
        // Only the actual table counts. Optimization probes build other tables.
        self.builder.diagnostic_usage = (!self.precedence_types.is_empty()
            || !self.conflict_exceptions.is_empty())
        .then(Default::default);
        collector.suppressed_shifts = self.suppressed_conflict_terms("shift_reduce_conflict");
        collector.suppressed_reductions = self.suppressed_conflict_terms("reduce_reduce_conflict");
        let track_reductions = confirmed.is_some() && self.builder.reduce_ambiguities.is_none();
        if track_reductions {
            self.builder.reduce_ambiguities = Some(BTreeMap::new());
        }
        let states = self.builder.build(augmented_idx, &mut collector);
        let states = match states {
            Ok(states) => states.states,
            Err(err) => {
                unreachable!("Error building grammar: {:?}", err);
            }
        };
        let mut states: Vec<IntermediateState<_, _>> = states.into_iter().map(Into::into).collect();
        for state in &mut states {
            for (_, ids) in &mut state.reduce_map {
                if ids.len() > 1 && self.has_take(ids.iter().copied()) {
                    ids.sort_by_key(|&id| self.reduction_rank(id));
                }
            }
        }

        // Compression can merge states with different lookahead bounds or
        // absorb a state into a shift chain. Capture its original context here.
        self.analysis_state = index
            .and_then(|i| StateDetails::inspect(&states, i))
            .map(Box::new);
        self.states = self.optimize_states(
            states,
            #[cfg(feature = "verification")]
            &collector,
        );
        #[cfg(all(test, feature = "verification-tests"))]
        self.verify_translation();
        self.resolved_layout = self.resolve_table_layout();
        self.note_recursive_merges();
        self.warn_table_usage();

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

        // Collect unresolved shift-reduce conflicts with backtraces.
        for (key @ (term, shift_rules, shift_rules_backtrace), reduce_rules) in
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

            let evidence = &collector.shift_evidence[key];
            if let Some(groups) = &mut confirmed
                && evidence.ambiguous_term.is_some()
            {
                groups.insert(self.infos.len(), BTreeSet::from([*term]));
            }
            self.infos.push(Info::ShiftReduceConflictGLR {
                coverage: evidence.coverage,
                term: *term,
                shift_rules: shift_rule_indices,
                shift_rules_backtrace: s_backtrace,
                reduce_rules: r_rules,
                shift_reduce_order: evidence.shift_order.unwrap_or_default(),
                counterexamples: evidence.examples.clone(),
            });
        }

        // Collect unresolved reduce-reduce conflicts with backtraces.
        for (reduce_rules, reduce_terms) in &collector.reduce_reduce_conflicts {
            let mut r_rules = Vec::new();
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

            // Match the order shown in conflict reports to the generated row.
            if self.has_take(r_rules.iter().map(|&(id, _)| id)) {
                r_rules.sort_by_key(|&(id, _)| self.reduction_rank(id));
            }
            let evidence = &collector.reduce_evidence[reduce_rules];
            if let Some(groups) = &mut confirmed
                && let Some(terms) = self
                    .builder
                    .reduce_ambiguities
                    .as_ref()
                    .and_then(|map| map.get(reduce_rules))
            {
                groups.insert(self.infos.len(), terms.clone());
            }
            let mut terms: Vec<_> = reduce_terms.iter().copied().collect();
            // The first term is also the target of the suggested quick fix.
            if let Some(t) = evidence.ambiguous_term {
                terms.sort_by_key(|&term| term != t);
            }
            self.infos.push(Info::ReduceReduceConflictGLR {
                coverage: evidence.coverage,
                terms,
                reduce_rules: r_rules,
                counterexamples: evidence.examples.clone(),
            });
        }
        if track_reductions {
            self.builder.reduce_ambiguities = None;
        }
        self.can_inspect_states = (!self.deny_conflicts && !self.deny_ambiguity)
            || self.denied_conflicts().next().is_none();
    }
}

impl Grammar {
    /// A merge-only value is discarded before any parent can read it.
    /// Normalization runs after liveness. Without optimization the
    /// default keeps the value alive, as for ordinary reductions.
    fn retains_value(&self, id: usize) -> bool {
        let nt = &self.nonterminals[id];
        nt.ruletype.is_some()
            && !self
                .merges
                .get(nt.name.value())
                .is_some_and(|merge| merge.local_only)
    }
}
