use std::collections::BTreeSet;

use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::builder::{
    ConflictAction, ConflictCounterexample, ConflictCoverage, LookaheadReason,
    format_derivation_pair,
};
use rusty_lr_core::production::ShiftReduceOrder;

use crate::error::{Info, Warning};
use crate::parser::location::Location;

use super::{Grammar, TerminalClass};

/// Severity of a user-facing diagnostic.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DiagnosticLevel {
    Error,
    Warning,
    Note,
    Help,
}

impl Info {
    fn glr_conflict_level(&self) -> Option<DiagnosticLevel> {
        let (coverage, examples) = match self {
            Info::ShiftReduceConflictGLR {
                coverage,
                counterexamples,
                ..
            }
            | Info::ReduceReduceConflictGLR {
                coverage,
                counterexamples,
                ..
            } => (coverage, counterexamples),
            _ => return None,
        };
        // A group can contain several sampled pairs. A bound on one pair
        // must not hide an ambiguity or an inconclusive result on another.
        Some(
            if examples
                .iter()
                .any(|e| matches!(e, ConflictCounterexample::Ambiguous { .. }))
            {
                DiagnosticLevel::Warning
            } else if !coverage.incomplete
                && !examples.is_empty()
                && examples.iter().all(|e| {
                    matches!(
                        e,
                        ConflictCounterexample::LookaheadConflict { bound: Some(_), .. }
                    )
                })
            {
                DiagnosticLevel::Help
            } else {
                DiagnosticLevel::Note
            },
        )
    }
}

/// Source highlight attached to a `RenderedDiagnostic`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DiagnosticLabel {
    pub location: Location,
    pub is_primary: bool,
    pub message: String,
}

/// Unified, consumer-friendly diagnostic representation shared across CLI, buildscript, LSP, and proc-macro.
#[derive(Debug, Clone)]
pub struct RenderedDiagnostic {
    pub level: DiagnosticLevel,
    /// Optional `%allow` diagnostic identifier (e.g. `"nonterm_unreachable"`).
    pub code: Option<&'static str>,
    /// Concise, user-facing headline describing the problem or resolution in grammar terms.
    pub title: String,
    /// Source locations to highlight (primary and secondary).
    pub labels: Vec<DiagnosticLabel>,
    /// Concrete examples, parse tree comparisons, and factual context.
    pub notes: Vec<String>,
    /// Actionable guidance for resolving or controlling the behavior.
    pub helps: Vec<String>,
    /// Optional `%allow ...;` suppression directive suggestion.
    pub allow_suggestion: Option<String>,
    /// Optional low-level LR(0) item backtraces (only shown when explicitly requested).
    pub backtrace_notes: Vec<String>,
}

impl RenderedDiagnostic {
    /// Format a build report with a separate line for each part in rustc
    /// and a single line in Cargo's build script protocol.
    pub fn format_build_conflict(&self, separator: &str) -> String {
        let mut message = self.title.clone();
        for note in &self.notes {
            message.push_str(separator);
            message.push_str(note);
        }
        if let Some(allow) = &self.allow_suggestion {
            message.push_str(separator);
            message.push_str(&format!("suppress with `{allow}`"));
        }
        message
    }

    /// Format into a concise, readable multi-line message suitable for LSP diagnostics and `compile_error!`.
    pub fn format_plain(&self, include_backtrace: bool) -> String {
        let mut out = self.title.clone();
        // The CLI displays the reduction order at the source spans. Editors
        // and compile_error! only receive this plain-text report.
        if (self.code == Some("reduce_reduce_conflict") && !self.notes.is_empty())
            || self.code == Some("type_inference")
        {
            for label in &self.labels {
                if self.code == Some("type_inference") && label.is_primary {
                    continue;
                }
                out.push('\n');
                out.push_str(&label.message);
            }
        }
        if !self.notes.is_empty() {
            out.push('\n');
            for note in &self.notes {
                out.push('\n');
                out.push_str(note);
            }
        }
        if !self.helps.is_empty() {
            out.push('\n');
            for help in &self.helps {
                out.push_str("\nhelp: ");
                out.push_str(help);
            }
        }
        if include_backtrace && !self.backtrace_notes.is_empty() {
            out.push('\n');
            for line in &self.backtrace_notes {
                out.push('\n');
                out.push_str(line);
            }
        }
        out
    }

    /// Collect deduplicated primary locations (falling back to all label locations if none are primary).
    pub fn primary_locations(&self) -> Vec<Location> {
        let mut locs: Vec<Location> = self
            .labels
            .iter()
            .filter(|l| l.is_primary)
            .map(|l| l.location)
            .collect();
        if locs.is_empty() {
            locs = self.labels.iter().map(|l| l.location).collect();
        }
        let mut deduped = Vec::new();
        for loc in locs {
            if !deduped.contains(&loc) {
                deduped.push(loc);
            }
        }
        deduped
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CounterexampleDisplayMode<'a> {
    ShiftReduce,
    /// Production IDs in the same order as the numbered source labels.
    ReduceReduce(&'a [usize]),
    /// Resolved conflict (`%left`/`%right`/`%prec`/`%dprec`): show `parsed as` vs `instead of`.
    ResolvedConflict,
}

/// Describe why a pair's prefix search stopped. A search limit does not
/// determine how many tokens an actual parse will need.
pub fn prefix_stop(reason: LookaheadReason) -> String {
    match reason {
        LookaheadReason::TokenLimit(n) => format!("The prefix search reached its {n}-token limit."),
        LookaheadReason::StackLimit(n) => {
            format!("The prefix search reached its limit of {n} parser stack entries.")
        }
        LookaheadReason::PairBudget => {
            "The prefix search reached its work limit for this pair of actions.".into()
        }
        LookaheadReason::TableBudget => {
            "The prefix search reached the work limit shared by all conflicts in this table.".into()
        }
        LookaheadReason::SharedEof => "Both branches may still accept at end of input.".into(),
        LookaheadReason::SpecialToken => {
            "The prefix search cannot follow a parser-only token such as `error`.".into()
        }
        LookaheadReason::IncompleteHistory => {
            "The prefix search could not verify every stack leading to this conflict.".into()
        }
    }
}

/// Wrap bare identifier tokens (e.g. `plus`, `eof`) in backticks for prose diagnostics,
/// while leaving already-quoted char/byte literals (`'+'`, `b'+'`) and bracketed classes (`['0'-'9']`) unquoted.
pub(crate) fn quote_token_for_prose(token: &str) -> String {
    if token.starts_with('\'')
        || token.starts_with('"')
        || token.starts_with("b'")
        || token.starts_with("b\"")
        || token.starts_with('[')
    {
        token.to_string()
    } else {
        format!("`{token}`")
    }
}

impl Grammar {
    /// Format a terminal symbol for prose messages (backticks only for bare identifiers).
    pub fn format_terminal_prose(&self, term: TerminalSymbol<TerminalClass>) -> String {
        quote_token_for_prose(&self.class_pretty_name_list(term, 5))
    }

    /// Format a terminal class's members concisely without dumping huge classes or exposing internal `TerminalClassN` names.
    pub fn format_class_members_summary(
        &self,
        class_idx: TerminalClass,
        exclude_other: bool,
        max_items: usize,
    ) -> String {
        let max_items = max_items.max(3);
        let class = &self.terminal_classes[class_idx];
        let terms: Vec<usize> = class
            .terminals
            .iter()
            .copied()
            .filter(|&t| !exclude_other || t != self.other_terminal_index)
            .collect();

        if terms.is_empty() {
            return quote_token_for_prose(&self.class_pretty_name_abbr(class_idx));
        }
        if terms.len() == 1 {
            return quote_token_for_prose(&self.term_pretty_name(terms[0]));
        }
        if terms.len() <= max_items {
            let joined = terms
                .iter()
                .map(|&t| self.term_pretty_name(t))
                .collect::<Vec<_>>()
                .join(", ");
            format!("[{joined}]")
        } else {
            let first = self.term_pretty_name(terms[0]);
            let second = self.term_pretty_name(terms[1]);
            let last = self.term_pretty_name(*terms.last().unwrap());
            format!("[{first}, {second}, ..., {last}] ({} entries)", terms.len())
        }
    }

    /// Format a list of terminal symbols concisely for prose, truncating when many classes participate.
    pub fn format_terminal_list(
        &self,
        terms: &[TerminalSymbol<TerminalClass>],
        max_terms: usize,
    ) -> String {
        let max_terms = max_terms.max(2);
        if terms.len() <= max_terms {
            terms
                .iter()
                .map(|&t| self.format_terminal_prose(t))
                .collect::<Vec<_>>()
                .join(", ")
        } else {
            let shown = terms[..max_terms]
                .iter()
                .map(|&t| self.format_terminal_prose(t))
                .collect::<Vec<_>>()
                .join(", ");
            format!("{shown}, ... (+{} more)", terms.len() - max_terms)
        }
    }

    /// Format the operator token name(s) associated with a precedence level, avoiding internal numeric indices.
    pub fn precedence_level_operators(&self, level: usize, max_items: usize) -> Option<String> {
        let mut names: BTreeSet<String> = BTreeSet::new();
        for (ident_or_lit, loc_level) in &self.precedence_levels {
            if *loc_level.value() == level {
                let s = match ident_or_lit {
                    crate::parser::args::IdentOrLiteral::Ident(s) => {
                        quote_token_for_prose(s.value())
                    }
                    crate::parser::args::IdentOrLiteral::Char(c) => format!("{:?}", c.value()),
                    crate::parser::args::IdentOrLiteral::Byte(b) => {
                        format!("b'{}'", (*b.value() as char).escape_default())
                    }
                };
                names.insert(s);
            }
        }
        if names.is_empty() {
            return None;
        }
        let max_items = max_items.max(2);
        let list: Vec<String> = names.into_iter().collect();
        if list.len() <= max_items {
            Some(list.join(", "))
        } else {
            Some(format!(
                "{}, ... (+{} more)",
                list[..max_items].join(", "),
                list.len() - max_items
            ))
        }
    }

    fn format_production_summary(&self, rule_idx: usize) -> String {
        self.builder.rules[rule_idx]
            .rule
            .clone()
            .map(
                |c| self.class_pretty_name_list(c, 5),
                |nt| self.nonterm_pretty_name(nt),
            )
            .to_string()
    }

    fn format_symbol_sequence(
        &self,
        syms: &[Symbol<TerminalSymbol<TerminalClass>, usize>],
    ) -> String {
        syms.iter()
            .filter_map(|sym| match *sym {
                Symbol::Terminal(TerminalSymbol::VirtualStart(_)) => None,
                Symbol::Terminal(t) => Some(self.class_pretty_name_list(t, 5)),
                Symbol::NonTerminal(nt) => Some(self.nonterm_pretty_name(nt)),
            })
            .collect::<Vec<_>>()
            .join(" ")
    }

    fn format_action_summary(
        &self,
        action: &ConflictAction,
        lookahead: Option<TerminalSymbol<TerminalClass>>,
    ) -> String {
        match action {
            ConflictAction::Reduce { production_idx } => {
                format!(
                    "reduce `{}`",
                    self.format_production_summary(*production_idx)
                )
            }
            ConflictAction::Shift { shift_rules } => {
                let mut uniq: Vec<usize> = Vec::new();
                for &r in shift_rules {
                    if !uniq.contains(&r) {
                        uniq.push(r);
                    }
                }
                let term_str = lookahead
                    .map(|t| format!(" {}", self.format_terminal_prose(t)))
                    .unwrap_or_default();
                match uniq.as_slice() {
                    [] => format!("shift{term_str}"),
                    [single] => format!(
                        "shift{term_str} in `{}`",
                        self.format_production_summary(*single)
                    ),
                    [first, rest @ ..] => format!(
                        "shift{term_str} ({} rules, e.g. `{}`)",
                        1 + rest.len(),
                        self.format_production_summary(*first)
                    ),
                }
            }
        }
    }

    fn push_rule_labels(
        &self,
        labels: &mut Vec<DiagnosticLabel>,
        rule_id: usize,
        is_primary: bool,
        def_prefix: &str,
        rule_message: &str,
    ) {
        let Some((nonterm, local_rule)) = self.get_rule_by_id(rule_id) else {
            return;
        };
        if let Some(root_location) = nonterm.root_location() {
            let msg = format!("{def_prefix}{} (auto-generated here)", nonterm.pretty_name);
            let label = DiagnosticLabel {
                location: root_location,
                is_primary,
                message: msg,
            };
            if !labels.contains(&label) {
                labels.push(label);
            }
        } else {
            let rule_location = nonterm.rules[local_rule].location();
            let rule_label = DiagnosticLabel {
                location: rule_location,
                is_primary,
                message: rule_message.to_string(),
            };
            if !labels.contains(&rule_label) {
                labels.push(rule_label);
            }
        }
    }

    fn shift_reduce_labels(
        &self,
        term: &str,
        shift_first: bool,
        shift_rules: &[usize],
        reduce_rules: &[(usize, Vec<String>)],
    ) -> Vec<DiagnosticLabel> {
        // A recursive production or several rules generated from one pattern
        // can supply both actions. Label each source span only once.
        let mut shifts = Vec::new();
        for &rule in shift_rules {
            let Some((nt, local)) = self.get_rule_by_id(rule) else {
                continue;
            };
            let location = nt
                .root_location()
                .unwrap_or_else(|| nt.rules[local].location());
            if !shifts.contains(&location) {
                shifts.push(location);
            }
        }

        let mut labels = Vec::new();
        for &(rule, _) in reduce_rules {
            let Some((nt, local)) = self.get_rule_by_id(rule) else {
                continue;
            };
            let (location, target) = match nt.root_location() {
                Some(span) => (span, "this pattern".to_string()),
                None => (nt.rules[local].location(), format!("`{}`", nt.pretty_name)),
            };
            let shared = shifts.contains(&location);
            let message = if !shared {
                format!("Finish {target} here")
            } else if shift_first {
                format!("Read {term} or finish {target} here")
            } else {
                format!("Finish {target} here or read the next {term}")
            };
            let label = DiagnosticLabel {
                location,
                is_primary: shared || !shift_first,
                message,
            };
            if !labels.contains(&label) {
                labels.push(label);
            }
        }
        for location in shifts {
            if !labels.iter().any(|label| label.location == location) {
                labels.push(DiagnosticLabel {
                    location,
                    is_primary: shift_first,
                    message: format!("Read {term} here"),
                });
            }
        }
        labels
    }

    // Use the target name unless several alternatives reduce to that name.
    // In that case refer to the source label, even in a later pair comparison.
    fn reduction_reference(&self, action: &ConflictAction, rules: &[usize]) -> String {
        let ConflictAction::Reduce { production_idx } = action else {
            unreachable!("a reduce/reduce example only contains reductions");
        };
        let name = |rule: usize| &self.nonterminals[self.builder.rules[rule].rule.lhs].pretty_name;
        let target = name(*production_idx);
        if rules
            .iter()
            .any(|&r| r != *production_idx && name(r) == target)
        {
            let index = rules
                .iter()
                .position(|r| r == production_idx)
                .expect("example production belongs to the conflict group");
            format!("Rule #{}", index + 1)
        } else {
            format!("`{target}`")
        }
    }

    fn format_counterexamples(
        &self,
        counterexamples: &[ConflictCounterexample<TerminalSymbol<TerminalClass>, usize>],
        lookahead: Option<TerminalSymbol<TerminalClass>>,
        mode: CounterexampleDisplayMode<'_>,
    ) -> Vec<String> {
        let mut lines = Vec::new();
        let multiple = counterexamples.len() > 1;
        let fmt_term = |t: TerminalSymbol<TerminalClass>| match t {
            TerminalSymbol::VirtualStart(_) => None,
            other => Some(self.class_pretty_name_list(other, 5)),
        };
        let fmt_nonterm = |nt: usize| self.nonterm_pretty_name(nt);

        let mut saw_any_ambiguous = false;
        let mut saw_unknown = false;
        let mut analysis_states = BTreeSet::new();

        for (idx, ce) in counterexamples.iter().enumerate() {
            let prefix_tag = if multiple {
                format!(" (case {})", idx + 1)
            } else {
                String::new()
            };

            match ce {
                ConflictCounterexample::Ambiguous {
                    example,
                    branch1_action,
                    branch2_action,
                    branch1_tree,
                    branch2_tree,
                    ..
                } => {
                    saw_any_ambiguous = true;
                    let example_str = self.format_symbol_sequence(example);
                    let (tree1, tree2) =
                        format_derivation_pair(branch1_tree, branch2_tree, fmt_term, fmt_nonterm);
                    lines.push(format!("example{prefix_tag}: `{example_str}`"));
                    if let CounterexampleDisplayMode::ReduceReduce(rules) = mode {
                        let first = self.reduction_reference(branch1_action, rules);
                        let second = self.reduction_reference(branch2_action, rules);
                        lines.push(format!("  {first}: `{tree1}`"));
                        lines.push(format!("  {second}: `{tree2}`"));
                        continue;
                    }
                    // When both branches cite the very same production, the
                    // action and grouping are the only differences to compare.
                    use ConflictAction::{Reduce, Shift};
                    let same_rule = match (branch1_action, branch2_action) {
                        (Reduce { production_idx }, Shift { shift_rules })
                        | (Shift { shift_rules }, Reduce { production_idx }) => {
                            !shift_rules.is_empty()
                                && shift_rules.iter().all(|r| r == production_idx)
                        }
                        _ => false,
                    };
                    let action = |branch: &ConflictAction| {
                        if same_rule && mode == CounterexampleDisplayMode::ShiftReduce {
                            match branch {
                                Reduce { .. } => "Reduce".to_string(),
                                Shift { .. } => "Shift".to_string(),
                            }
                        } else {
                            format!("({})", self.format_action_summary(branch, lookahead))
                        }
                    };
                    let a1 = action(branch1_action);
                    let a2 = action(branch2_action);

                    if mode == CounterexampleDisplayMode::ResolvedConflict {
                        lines.push(format!("  parsed as {a1}:  `{tree1}`"));
                        lines.push(format!("  instead of {a2}: `{tree2}`"));
                    } else {
                        lines.push("  Parse order:".into());
                        lines.push(format!("  1. {a1}: `{tree1}`"));
                        lines.push(format!("  2. {a2}: `{tree2}`"));
                    }
                }
                ConflictCounterexample::LookaheadConflict {
                    prefix,
                    lookahead: la,
                    branch1_action,
                    branch2_action,
                    continuation,
                    branch1_next,
                    branch2_next,
                    bound,
                    witness,
                    unknown,
                } => {
                    let la_prose = self.format_terminal_prose(*la);
                    let action = |branch| match mode {
                        CounterexampleDisplayMode::ReduceReduce(rules) => {
                            self.reduction_reference(branch, rules)
                        }
                        _ => self.format_action_summary(branch, Some(*la)),
                    };
                    let a1 = action(branch1_action);
                    let a2 = action(branch2_action);
                    let show_next = witness.is_none()
                        && branch1_next != branch2_next
                        && !branch1_next.is_empty()
                        && !branch2_next.is_empty();
                    // When no next-token comparison names the branches, identify
                    // the pair in the heading of a larger reduction group.
                    let prefix_tag = match mode {
                        CounterexampleDisplayMode::ReduceReduce(rules)
                            if rules.len() > 2 && !show_next =>
                        {
                            format!("{prefix_tag} for {a1} and {a2}")
                        }
                        _ => prefix_tag,
                    };
                    let actions = match mode {
                        CounterexampleDisplayMode::ShiftReduce => {
                            Some(format!("Parse order: {a1} before {a2}."))
                        }
                        CounterexampleDisplayMode::ResolvedConflict => {
                            Some(format!("Competing actions: {a1} vs {a2}."))
                        }
                        CounterexampleDisplayMode::ReduceReduce(_) => None,
                    };
                    if let Some(proof) = witness {
                        analysis_states.insert(proof.state);
                        let word = |ts: &[TerminalSymbol<TerminalClass>]| {
                            let render = |slice: &[TerminalSymbol<TerminalClass>]| {
                                slice
                                    .iter()
                                    .map(|&t| self.format_terminal_prose(t))
                                    .collect::<Vec<_>>()
                                    .join(" ")
                            };
                            if ts.len() > 16 {
                                format!(
                                    "{} … ({} tokens omitted) … {}",
                                    render(&ts[..8]),
                                    ts.len() - 16,
                                    render(&ts[ts.len() - 8..])
                                )
                            } else {
                                render(ts)
                            }
                        };
                        let entry = if let Some((i, j)) = proof.repeat_entry {
                            format!(
                                "{} ({})^n {}",
                                word(&proof.entry[..i]),
                                word(&proof.entry[i..j]),
                                word(&proof.entry[j..])
                            )
                            .trim()
                            .to_owned()
                        } else {
                            word(&proof.entry)
                        };
                        lines.push(format!(
                            "Lookahead{prefix_tag}: no fixed lookahead is sufficient to distinguish these alternatives (state {} before compression).",
                            proof.state
                        ));
                        if !entry.is_empty() {
                            let repeat = if proof.repeat_entry.is_some() {
                                " (n >= 1)"
                            } else {
                                ""
                            };
                            lines.push(format!("  Input before the conflict: {entry}{repeat}"));
                        }
                        let pattern = |i: usize| {
                            format!("{} ({})…", word(&proof.head[i]), word(&proof.cycle[i]))
                        };
                        lines.push(format!(
                            "  Both branches can read arbitrarily long prefixes of {} and still finish.",
                            pattern(0)
                        ));
                        if proof.cycle[0] != proof.cycle[1] || proof.head[0] != proof.head[1] {
                            lines.push(format!(
                                "  The second branch reads the same tokens in groups of {}.",
                                pattern(1)
                            ));
                        }
                        if let Some(actions) = actions {
                            lines.push(format!("  {actions}"));
                        }
                        continue;
                    }
                    if let Some(bound) = bound {
                        analysis_states.insert(bound.state);
                        lines.push(format!(
                            "Lookahead{prefix_tag}: These alternatives can be distinguished with at most {0} tokens of lookahead, including {la_prose} (k <= {0}, state {1} before compression).",
                            bound.tokens, bound.state
                        ));
                    } else if let Some((state, reason)) = unknown {
                        saw_unknown = true;
                        analysis_states.insert(*state);
                        lines.push(format!(
                            "Lookahead{prefix_tag}: The analysis could not determine a lookahead bound for this pair (state {state} before compression)."
                        ));
                        lines.push(format!("  {}", prefix_stop(*reason)));
                    }
                    let prefix_str = if prefix.len() > 16 {
                        format!(
                            "… {}",
                            self.format_symbol_sequence(&prefix[prefix.len() - 16..])
                        )
                    } else {
                        self.format_symbol_sequence(prefix)
                    };
                    let at = if prefix_str.is_empty() {
                        "At the start".to_string()
                    } else {
                        format!("After {prefix_str}")
                    };
                    let example = format!("{at}, the parser sees {la_prose}.");
                    if !continuation.is_empty() {
                        let tokens = continuation
                            .iter()
                            .map(|&t| self.format_terminal_prose(t))
                            .collect::<Vec<_>>()
                            .join(" ");
                        lines.push(format!(
                            "  {example} Both branches can then shift {tokens}."
                        ));
                    }
                    if show_next {
                        if continuation.is_empty() {
                            lines.push(format!("  {example}"));
                        }
                        let n1 = self.format_terminal_list(branch1_next, 5);
                        let n2 = self.format_terminal_list(branch2_next, 5);
                        match mode {
                            CounterexampleDisplayMode::ShiftReduce => {
                                lines.push("  Parse order:".into());
                                lines.push(format!("  1. ({a1}): expects {n1}"));
                                lines.push(format!("  2. ({a2}): expects {n2}"));
                            }
                            CounterexampleDisplayMode::ReduceReduce(_) => {
                                lines.push(format!("  {a1} expects {n1} and {a2} expects {n2}."));
                            }
                            CounterexampleDisplayMode::ResolvedConflict => {
                                lines.push(format!("  branch 1 ({a1}): expects {n1}"));
                                lines.push(format!("  branch 2 ({a2}): expects {n2}"));
                            }
                        }
                    } else if continuation.is_empty() {
                        let suffix = actions.map(|text| format!(" {text}")).unwrap_or_default();
                        lines.push(format!("  {example}{suffix}"));
                    } else if let Some(actions) = actions {
                        lines.push(format!("  {actions}"));
                    }
                }
            }
        }

        if mode != CounterexampleDisplayMode::ResolvedConflict && saw_any_ambiguous {
            if multiple {
                lines.push("Each example compares two actions. Another branch may succeed before either one.".into());
            }
            lines.push(
                "`parse()` returns the first successful parse. `parse_all()` iterates over all successful parses.".into(),
            );
        }

        if saw_unknown {
            lines.push(
                "An unknown result alone does not imply ambiguity or rule out a finite bound."
                    .into(),
            );
        }
        // Several action pairs in a group can refer to the same state.
        if self.can_inspect_states && !analysis_states.is_empty() {
            let options = analysis_states
                .into_iter()
                .map(|i| format!("`--analysis-state {i}`"))
                .collect::<Vec<_>>()
                .join(" or ");
            lines.push(format!(
                "Use `--analyze` and {options} with the same `--optimize` setting."
            ));
        }
        lines
    }

    fn describe_shift_reduce_resolution_reason(
        &self,
        term_prose: &str,
        shift_prec: usize,
        reduce_rules: &[(usize, usize)],
        shift_won: bool,
    ) -> String {
        let mut other_ops: BTreeSet<String> = BTreeSet::new();
        let mut has_assoc = false;

        for &(_, reduce_prec) in reduce_rules {
            if shift_prec != reduce_prec {
                if let Some(op) = self.precedence_level_operators(reduce_prec, 3) {
                    other_ops.insert(op);
                }
            } else {
                has_assoc = true;
            }
        }

        let reduce_ops_str = if other_ops.is_empty() {
            None
        } else {
            Some(other_ops.into_iter().collect::<Vec<_>>().join(", "))
        };

        if shift_won {
            match (reduce_ops_str, has_assoc) {
                (Some(ops), false) => format!("{term_prose} > {ops} precedence"),
                (None, true) => "right-associative via `%right`".to_string(),
                (Some(ops), true) => format!("{term_prose} > {ops} precedence or `%right`"),
                (None, false) => "higher precedence on Shift".to_string(),
            }
        } else {
            match (reduce_ops_str, has_assoc) {
                (Some(ops), false) => format!("{ops} > {term_prose} precedence"),
                (None, true) => "left-associative via `%left`".to_string(),
                (Some(ops), true) => format!("{ops} > {term_prose} precedence or `%left`"),
                (None, false) => "higher precedence on Reduce".to_string(),
            }
        }
    }

    /// Render a `Warning` into a unified consumer-friendly `RenderedDiagnostic`.
    pub fn render_warning(&self, warning: &Warning) -> RenderedDiagnostic {
        let code = Some(warning.name());
        let allow_suggestion = Some(warning.suggestion(self));

        let single = |location, label: &str, help: &str| RenderedDiagnostic {
            level: DiagnosticLevel::Warning,
            code,
            title: warning.short_message(self),
            labels: vec![DiagnosticLabel {
                location,
                is_primary: true,
                message: label.into(),
            }],
            notes: Vec::new(),
            helps: vec![help.into()],
            allow_suggestion: allow_suggestion.clone(),
            backtrace_notes: Vec::new(),
        };

        match warning {
            Warning::ValuelessReference {
                symbol,
                location,
                position,
                ..
            } => {
                let mut report = single(
                    *location,
                    "this position has no value",
                    &format!(
                        "Give `{symbol}` a result type, or use `@{position}` if you need its location"
                    ),
                );
                report.labels.push(DiagnosticLabel {
                    location: symbol.location(),
                    is_primary: false,
                    message: format!("`{symbol}` carries no semantic value"),
                });
                report
            }
            Warning::EmptyTerminalSet { location, .. } => single(
                *location,
                "no token can match here",
                "Check the included ranges, exclusions and complements",
            ),
            Warning::MixedCaseRange { location, .. } => single(
                *location,
                "this range crosses the gap between upper and lower case",
                "Use separate ranges if you only want ASCII letters",
            ),
            Warning::OverlappingSetItems {
                location, previous, ..
            } => {
                let mut report = single(
                    *location,
                    "this item overlaps an earlier item",
                    "Check the bounds or combine the overlapping ranges",
                );
                report.labels.push(DiagnosticLabel {
                    location: *previous,
                    is_primary: false,
                    message: "the same token is included here".into(),
                });
                report
            }
            Warning::AmbiguousBinding {
                location,
                first,
                last,
                ..
            } => {
                let mut report = single(
                    *location,
                    "this name refers to the last binding",
                    "Use distinct names or refer to positions such as `$1` and `@1`",
                );
                for (loc, message) in [
                    (first, "earlier binding"),
                    (last, "binding selected by this name"),
                ] {
                    report.labels.push(DiagnosticLabel {
                        location: *loc,
                        is_primary: false,
                        message: message.into(),
                    });
                }
                report
            }
            Warning::UnusedBinding { binding, .. } => single(
                binding.location(),
                "unused binding",
                "Check for a repeated operand in the action, or omit the binding name",
            ),
            Warning::UnusedConflictAllow { location, .. } => single(
                *location,
                "this exception does not suppress a conflict",
                "Check the target and conflict kind, or remove the exception if it is obsolete",
            ),
            Warning::UnusedAssociativity { location, .. } => single(
                *location,
                "only the precedence level was used",
                "Consider `%precedence` if equal levels should leave the choice unresolved",
            ),
            Warning::UnusedPrecedenceSymbol { symbol } => single(
                symbol.location(),
                "this member was never compared",
                "Check the other members and any explicit `%prec` references before editing the declaration",
            ),
            Warning::UnusedPrecOverride { location, .. } => single(
                *location,
                "this production's precedence was never compared",
                "Check which production actually competes with a shift on this lookahead",
            ),
            Warning::EmptyAlternative { location, .. } => single(
                *location,
                "this alternative consumes no input",
                "Remove one `|` if the empty alternative was accidental",
            ),
            Warning::NullableListItem { location, .. } => single(
                *location,
                "this item can derive the empty string",
                "Require the item to consume input if you want to exclude empty fields",
            ),
            Warning::UnusedPrecedence { location, .. } => single(
                *location,
                "this level was never compared",
                "Check the lookahead and the production's precedence, including any `%prec` override",
            ),
            Warning::BindingShadow {
                binding, previous, ..
            } => RenderedDiagnostic {
                level: DiagnosticLevel::Warning,
                code,
                title: warning.short_message(self),
                labels: vec![
                    DiagnosticLabel {
                        location: binding.location(),
                        is_primary: true,
                        message: "name bound again here".into(),
                    },
                    DiagnosticLabel {
                        location: *previous,
                        is_primary: false,
                        message: "previous binding here".into(),
                    },
                ],
                notes: Vec::new(),
                helps: vec![
                    "Use distinct names or refer to patterns by position, such as `$1` and `@1`"
                        .into(),
                ],
                allow_suggestion,
                backtrace_notes: Vec::new(),
            },
            Warning::SubstitutionTypo { name, .. } => RenderedDiagnostic {
                level: DiagnosticLevel::Warning,
                code,
                title: warning.short_message(self),
                labels: vec![DiagnosticLabel {
                    location: name.location(),
                    is_primary: true,
                    message: "left unchanged in the generated Rust".into(),
                }],
                notes: Vec::new(),
                helps: Vec::new(),
                allow_suggestion,
                backtrace_notes: Vec::new(),
            },
            Warning::DeprecatedDirective { location, .. } => RenderedDiagnostic {
                level: DiagnosticLevel::Warning,
                code,
                title: warning.short_message(self),
                labels: vec![DiagnosticLabel {
                    location: *location,
                    is_primary: true,
                    message: "remove this directive".into(),
                }],
                notes: Vec::new(),
                helps: Vec::new(),
                allow_suggestion,
                backtrace_notes: Vec::new(),
            },
            Warning::ListAllocator { location, .. } => RenderedDiagnostic {
                level: DiagnosticLevel::Warning,
                code,
                title: warning.short_message(self),
                labels: vec![DiagnosticLabel {
                    location: *location,
                    is_primary: true,
                    message: "the list uses the context allocator".into(),
                }],
                notes: Vec::new(),
                helps: Vec::new(),
                allow_suggestion,
                backtrace_notes: Vec::new(),
            },
            Warning::AmbiguousRepetition {
                location, count, ..
            } => RenderedDiagnostic {
                level: DiagnosticLevel::Warning,
                code,
                title: warning.short_message(self),
                labels: vec![DiagnosticLabel {
                    location: *location,
                    is_primary: true,
                    message: "repetition at the end of an alternative".into(),
                }],
                notes: Vec::new(),
                helps: vec![format!(
                    "Write '{{{count},{count}}}' to make the repetition explicit"
                )],
                allow_suggestion,
                backtrace_notes: Vec::new(),
            },
            Warning::NonTermUnreachable { nonterm_name } => {
                let name = nonterm_name.value();
                RenderedDiagnostic {
                    level: DiagnosticLevel::Warning,
                    code,
                    title: format!(
                        "Unreachable non-terminal `{name}`: never referenced from any start symbol"
                    ),
                    labels: vec![DiagnosticLabel {
                        location: nonterm_name.location(),
                        is_primary: true,
                        message: "defined here (never reached from start symbol)".to_string(),
                    }],
                    notes: vec![
                        "This non-terminal is removed during grammar optimization.".to_string(),
                    ],
                    helps: vec![format!(
                        "Remove `{name}` or reference it from a reachable production"
                    )],
                    allow_suggestion,
                    backtrace_notes: Vec::new(),
                }
            }
            Warning::NonTermUnproductive { nonterm_name } => {
                let name = nonterm_name.value();
                RenderedDiagnostic {
                    level: DiagnosticLevel::Warning,
                    code,
                    title: format!(
                        "Unproductive non-terminal `{name}`: cannot derive any sequence of tokens"
                    ),
                    labels: vec![DiagnosticLabel {
                        location: nonterm_name.location(),
                        is_primary: true,
                        message: "defined here (has no terminating derivation)".to_string(),
                    }],
                    notes: vec![
                        "Every production of this non-terminal cycles without a base case, so it is removed during optimization."
                            .to_string(),
                    ],
                    helps: vec![format!(
                        "Add a base-case production for `{name}` or remove it"
                    )],
                    allow_suggestion,
                    backtrace_notes: Vec::new(),
                }
            }
            Warning::UnusedNonTermData { nonterm_name } => {
                let name = nonterm_name.value();
                RenderedDiagnostic {
                    level: DiagnosticLevel::Warning,
                    code,
                    title: format!(
                        "Unused semantic value on `{name}`: its data type is never used in any reduce action"
                    ),
                    labels: vec![DiagnosticLabel {
                        location: nonterm_name.location(),
                        is_primary: true,
                        message: "semantic value type defined here".to_string(),
                    }],
                    notes: Vec::new(),
                    helps: vec![format!(
                        "Consider removing the type annotation on `{name}` to avoid storing unused values"
                    )],
                    allow_suggestion,
                    backtrace_notes: Vec::new(),
                }
            }
            Warning::UnusedTerminals { class_idx } => {
                let members = self.format_class_members_summary(*class_idx, true, 5);
                RenderedDiagnostic {
                    level: DiagnosticLevel::Warning,
                    code,
                    title: format!(
                        "Unused token(s) {members}: defined but never used in any production rule"
                    ),
                    labels: Vec::new(),
                    notes: Vec::new(),
                    helps: vec![
                        "Before removing an unused `%token`, check whether it shadows a later pattern"
                            .to_string(),
                    ],
                    allow_suggestion,
                    backtrace_notes: Vec::new(),
                }
            }
        }
    }

    fn describe_coverage(coverage: ConflictCoverage, notes: &mut Vec<String>) {
        if coverage.incomplete {
            notes.push("Some action pairs could not be checked. The examples only cover the reported pairs.".into());
        }
    }

    /// Per-pair CLI summaries for fully covered groups with finite bounds.
    /// Keep the full explanation for ambiguous, mixed or incomplete reports.
    pub fn bounded_lookahead_notes(&self, info: &Info) -> Option<Vec<String>> {
        if info.glr_conflict_level() != Some(DiagnosticLevel::Help) {
            return None;
        }
        let (examples, order) = match info {
            Info::ShiftReduceConflictGLR {
                counterexamples,
                shift_reduce_order,
                ..
            } => (
                counterexamples,
                match shift_reduce_order {
                    ShiftReduceOrder::ShiftFirst => "Shift first",
                    _ => "Reduce first",
                },
            ),
            Info::ReduceReduceConflictGLR {
                counterexamples, ..
            } => (counterexamples, "Follow the numbered labels in order"),
            _ => return None,
        };
        let action = |a: &ConflictAction| match a {
            ConflictAction::Shift { .. } => String::from("shift"),
            ConflictAction::Reduce { production_idx: id } => format!(
                "reduce {} #{id}",
                self.nonterm_pretty_name(self.builder.rules[*id].rule.lhs)
            ),
        };
        let level = match self.optimization {
            crate::Optimization::None => "none",
            crate::Optimization::Balanced => "balanced",
            crate::Optimization::Speed => "speed",
            crate::Optimization::Size => "size",
        };
        let mut notes = vec![format!(
            "{order} · k includes the current token · before compression · --optimize {level}"
        )];
        for (i, example) in examples.iter().enumerate() {
            let ConflictCounterexample::LookaheadConflict {
                lookahead,
                branch1_action,
                branch2_action,
                bound: Some(bound),
                ..
            } = example
            else {
                return None;
            };
            notes.push(format!(
                "  Case {} · state {} on {} · {} / {} · k <= {}",
                i + 1,
                bound.state,
                self.format_terminal_prose(*lookahead),
                action(branch1_action),
                action(branch2_action),
                bound.tokens,
            ));
        }
        notes.push("Omit --compact-lookahead for the full explanation.".into());
        Some(notes)
    }

    fn conflict_summary(
        conflict: &str,
        order: &str,
        examples: &[ConflictCounterexample<TerminalSymbol<TerminalClass>, usize>],
        grouped: bool,
        coverage: ConflictCoverage,
    ) -> String {
        let mut results = Vec::new();
        for example in examples {
            let text = match example {
                ConflictCounterexample::Ambiguous { .. } => "ambiguous".into(),
                ConflictCounterexample::LookaheadConflict {
                    bound: Some(bound), ..
                } => format!("k <= {}", bound.tokens),
                ConflictCounterexample::LookaheadConflict {
                    witness: Some(_), ..
                } => "no fixed lookahead".into(),
                ConflictCounterexample::LookaheadConflict {
                    unknown: Some((_, reason)),
                    ..
                } => {
                    let limit = match reason {
                        LookaheadReason::TokenLimit(n) => format!("{n}-token limit"),
                        LookaheadReason::StackLimit(n) => format!("stack limit of {n}"),
                        LookaheadReason::PairBudget => "pair work limit".into(),
                        LookaheadReason::TableBudget => "table work limit".into(),
                        LookaheadReason::SharedEof => "shared EOF".into(),
                        LookaheadReason::SpecialToken => "special token".into(),
                        LookaheadReason::IncompleteHistory => "incomplete stack history".into(),
                    };
                    format!("unknown ({limit})")
                }
                ConflictCounterexample::LookaheadConflict { .. } => "unknown".into(),
            };
            if !results.contains(&text) {
                results.push(text);
            }
        }
        // A group may span several terminals, states or action pairs. Never
        // promote a bound for one example to a bound on the entire group.
        let result = if results.is_empty() {
            "no example found".into()
        } else if grouped || examples.len() > 1 {
            format!("sampled pairs: {}", results.join(", "))
        } else {
            results.pop().unwrap()
        };
        let partial = if coverage.incomplete {
            " | incomplete pair search"
        } else {
            ""
        };
        format!("{conflict} | {result}{partial} | {order}").replace(['\r', '\n'], " ")
    }

    /// Render an `Info` diagnostic into a unified consumer-friendly `RenderedDiagnostic`.
    pub fn render_info(&self, info: &Info) -> RenderedDiagnostic {
        let mut report = self.render_info_impl(info, false);
        if report.level == DiagnosticLevel::Error {
            let policy = if self.deny_conflicts {
                "%deny conflicts;"
            } else {
                "%deny ambiguity;"
            };
            report
                .notes
                .push(format!("This conflict is an error because of `{policy}`."));
        }
        report
    }

    /// Keep the source labels and suppression metadata, but summarize GLR
    /// conflicts in one line for proc macros and Cargo build output.
    pub fn render_build_info(&self, info: &Info) -> RenderedDiagnostic {
        self.render_info_impl(info, true)
    }

    /// One report per grammar by default. Filter before counting so the
    /// suggested directive always targets the first visible highest priority group.
    pub fn render_build_conflicts(&self, per_group: bool) -> Vec<RenderedDiagnostic> {
        let mut counts = [0usize; 3];
        let mut first = None;
        let mut reports = Vec::new();
        for info in &self.infos {
            let Some(level) = info.glr_conflict_level() else {
                continue;
            };
            if self.is_info_allowed(info) || self.denies_conflict(info) {
                continue;
            }
            if per_group {
                reports.push(self.render_build_info(info));
                continue;
            }
            let rank = match level {
                DiagnosticLevel::Warning => 0,
                DiagnosticLevel::Note => 1,
                DiagnosticLevel::Help => 2,
                DiagnosticLevel::Error => unreachable!(),
            };
            counts[rank] += 1;
            if first.is_none_or(|(best, _)| rank < best) {
                first = Some((rank, info));
            }
        }
        if let Some((_, info)) = first {
            let mut report = self.render_build_info(info);
            let total = counts.iter().sum::<usize>();
            if total > 1 {
                let breakdown = counts
                    .into_iter()
                    .zip(["warning", "note", "hint"])
                    .filter(|(count, _)| *count != 0)
                    .map(|(count, name)| {
                        format!("{count} {name}{}", if count == 1 { "" } else { "s" })
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                report.notes.push(report.title);
                report.title = format!("{total} conflict groups ({breakdown})");
            }
            reports.push(report);
        }
        reports
    }

    fn render_info_impl(&self, info: &Info, brief: bool) -> RenderedDiagnostic {
        let code = Some(info.name());
        let allow_suggestion = Some(info.suggestion(self));

        let evidence = info.glr_conflict_level().unwrap_or(DiagnosticLevel::Note);
        let level = if self.denies_conflict(info) {
            DiagnosticLevel::Error
        } else {
            evidence
        };
        let summary = |title, labels| RenderedDiagnostic {
            level,
            code,
            title,
            labels,
            allow_suggestion: allow_suggestion.clone(),
            notes: Vec::new(),
            helps: Vec::new(),
            backtrace_notes: Vec::new(),
        };
        match info {
            Info::RecursiveMerge {
                nonterm_name,
                production_idx,
            } => {
                let name = nonterm_name.value();
                let production = self.format_production_summary(*production_idx);
                let mut labels = vec![DiagnosticLabel {
                    location: nonterm_name.location(),
                    is_primary: true,
                    message: "Combines matching alternatives before the parent action runs".into(),
                }];
                self.push_rule_labels(
                    &mut labels,
                    *production_idx,
                    false,
                    "",
                    "Can shift or reduce on its own operator",
                );
                let mut report = summary(
                    format!(
                        "With `%merge {name}`, even `parse()` may run exponentially many reduce actions for `{production}`"
                    ),
                    labels,
                );
                let help = format!(
                    "If you only need the first successful grouping, remove `%merge {name}` and let the parser backtrack on failure."
                );
                if brief {
                    report.notes.push(help);
                } else {
                    report.helps.push(help);
                }
                report
            }
            Info::TerminalsMerged { class_idx } => {
                let members = self.format_class_members_summary(*class_idx, false, 5);
                RenderedDiagnostic {
                    level: DiagnosticLevel::Note,
                    code,
                    title: format!(
                        "Grouped equivalent tokens {members} into a single parser table column"
                    ),
                    labels: Vec::new(),
                    notes: vec![
                        "These tokens behave identically in every parser state, so they share one table column."
                            .to_string(),
                    ],
                    helps: Vec::new(),
                    allow_suggestion,
                    backtrace_notes: Vec::new(),
                }
            }
            Info::RedundantRuleRemoved { rule_location } => RenderedDiagnostic {
                level: DiagnosticLevel::Note,
                code,
                title:
                    "Merged duplicate production alternative into an equivalent terminal-class rule"
                        .to_string(),
                labels: vec![DiagnosticLabel {
                    location: *rule_location,
                    is_primary: true,
                    message: "merged here".to_string(),
                }],
                notes: Vec::new(),
                helps: Vec::new(),
                allow_suggestion,
                backtrace_notes: Vec::new(),
            },
            Info::UnitProductionEliminated {
                nonterm_name,
                rule_location,
            } => {
                let name = nonterm_name.value();
                RenderedDiagnostic {
                    level: DiagnosticLevel::Note,
                    code,
                    title: format!("Inlined trivial pass-through non-terminal `{name}`"),
                    labels: vec![
                        DiagnosticLabel {
                            location: nonterm_name.location(),
                            is_primary: true,
                            message: "non-terminal inlined during optimization".to_string(),
                        },
                        DiagnosticLabel {
                            location: *rule_location,
                            is_primary: false,
                            message: "sole pass-through production".to_string(),
                        },
                    ],
                    notes: vec![format!(
                        "`{name}` has only one pass-through production and was replaced directly by its child symbol."
                    )],
                    helps: Vec::new(),
                    allow_suggestion,
                    backtrace_notes: Vec::new(),
                }
            }
            Info::GlrOptionalExpanded {
                nonterm_name,
                rule_location,
                before,
                after,
            } => {
                let name = nonterm_name.value();
                let mut notes = vec![
                    "Expanded because an auto-generated optional empty branch formed a zero-consuming GLR reduce cycle."
                        .to_string(),
                    format!("before: {before}"),
                ];
                notes.extend(after.iter().map(|rule| format!("after:  {rule}")));
                RenderedDiagnostic {
                    level: DiagnosticLevel::Note,
                    code,
                    title: format!(
                        "Expanded optional pattern in `{name}` to prevent an infinite GLR reduce cycle"
                    ),
                    labels: vec![
                        DiagnosticLabel {
                            location: *rule_location,
                            is_primary: true,
                            message: "production expanded here".to_string(),
                        },
                        DiagnosticLabel {
                            location: nonterm_name.location(),
                            is_primary: false,
                            message: "left-hand side defined here".to_string(),
                        },
                    ],
                    notes,
                    helps: Vec::new(),
                    allow_suggestion,
                    backtrace_notes: Vec::new(),
                }
            }
            Info::ReduceReduceConflictResolved {
                max_priority,
                terms,
                reduce_rules,
                deleted_rules,
                counterexamples,
            } => {
                let mut labels = Vec::new();
                let mut deleted_priorities: BTreeSet<usize> = BTreeSet::new();
                for &rule in reduce_rules {
                    let priority = self.builder.rules[rule].priority;
                    self.push_rule_labels(
                        &mut labels,
                        rule,
                        true,
                        "selected (Reduce): ",
                        &format!("selected (Reduce, `%dprec` {priority})"),
                    );
                }
                for &del in deleted_rules {
                    let priority = self.builder.rules[del].priority;
                    deleted_priorities.insert(priority);
                    self.push_rule_labels(
                        &mut labels,
                        del,
                        false,
                        "discarded (Reduce): ",
                        &format!("discarded (Reduce, lower `%dprec` {priority})"),
                    );
                }
                let reason = if deleted_priorities.len() == 1 {
                    let low = *deleted_priorities.iter().next().unwrap();
                    format!("`%dprec` {max_priority} > {low}")
                } else {
                    format!("`%dprec` priority {max_priority}")
                };
                let title = if terms.is_empty() {
                    format!("Reduce/Reduce conflict resolved as Reduce ({reason})")
                } else {
                    let terms_str = self.format_terminal_list(terms, 5);
                    format!("Reduce/Reduce conflict on {terms_str} resolved as Reduce ({reason})")
                };
                let notes = self.format_counterexamples(
                    counterexamples,
                    terms.first().copied(),
                    CounterexampleDisplayMode::ResolvedConflict,
                );
                RenderedDiagnostic {
                    level: DiagnosticLevel::Note,
                    code,
                    title,
                    labels,
                    notes,
                    helps: vec!["Adjust rule priority with `%dprec <n>` if needed".to_string()],
                    allow_suggestion,
                    backtrace_notes: Vec::new(),
                }
            }
            Info::ShiftReduceConflictResolvedShift {
                term,
                shift_prec,
                shift_rules,
                reduce_rules,
                counterexamples,
            } => {
                let term_prose = self.format_terminal_prose(*term);
                let reason = self.describe_shift_reduce_resolution_reason(
                    &term_prose,
                    *shift_prec,
                    reduce_rules,
                    true,
                );
                let mut labels = Vec::new();
                for &shift_rule in shift_rules {
                    self.push_rule_labels(
                        &mut labels,
                        shift_rule,
                        true,
                        "selected (Shift): ",
                        &format!("selected (Shift on {term_prose})"),
                    );
                }
                for &(reduce_rule, reduce_prec) in reduce_rules {
                    let label_msg = if *shift_prec > reduce_prec {
                        match self.precedence_level_operators(reduce_prec, 2) {
                            Some(op) => {
                                format!("discarded (Reduce): {op} < {term_prose} precedence")
                            }
                            None => {
                                format!("discarded (Reduce): lower precedence than {term_prose}")
                            }
                        }
                    } else {
                        "discarded (Reduce): right-associative via `%right`".to_string()
                    };
                    self.push_rule_labels(
                        &mut labels,
                        reduce_rule,
                        false,
                        "discarded (Reduce): ",
                        &label_msg,
                    );
                    if let Some((nonterm_info, local_id)) = self.get_rule_by_id(reduce_rule) {
                        if !nonterm_info.is_auto_generated() {
                            if let Some(prec_loc) = nonterm_info.rules[local_id].prec {
                                let op_label = DiagnosticLabel {
                                    location: prec_loc.location(),
                                    is_primary: false,
                                    message: "precedence of discarded rule comes from here"
                                        .to_string(),
                                };
                                if !labels.contains(&op_label) {
                                    labels.push(op_label);
                                }
                            }
                        }
                    }
                }
                let notes = self.format_counterexamples(
                    counterexamples,
                    Some(*term),
                    CounterexampleDisplayMode::ResolvedConflict,
                );
                RenderedDiagnostic {
                    level: DiagnosticLevel::Note,
                    code,
                    title: format!(
                        "Shift/Reduce conflict on {term_prose} resolved as Shift ({reason})"
                    ),
                    labels,
                    notes,
                    helps: vec![
                        "Precedence order is declared from lowest to highest via `%left`, `%right`, or `%precedence` (override per rule with `%prec`)"
                            .to_string(),
                    ],
                    allow_suggestion,
                    backtrace_notes: Vec::new(),
                }
            }
            Info::ShiftReduceConflictResolvedReduce {
                term,
                shift_prec,
                shift_rules,
                reduce_rules,
                counterexamples,
            } => {
                let term_prose = self.format_terminal_prose(*term);
                let reason = self.describe_shift_reduce_resolution_reason(
                    &term_prose,
                    *shift_prec,
                    reduce_rules,
                    false,
                );
                let mut labels = Vec::new();
                for &(reduce_rule, reduce_prec) in reduce_rules {
                    let label_msg = if reduce_prec > *shift_prec {
                        match self.precedence_level_operators(reduce_prec, 2) {
                            Some(op) => {
                                format!("selected (Reduce): {op} > {term_prose} precedence")
                            }
                            None => {
                                format!("selected (Reduce): higher precedence than {term_prose}")
                            }
                        }
                    } else {
                        "selected (Reduce): left-associative via `%left`".to_string()
                    };
                    self.push_rule_labels(
                        &mut labels,
                        reduce_rule,
                        true,
                        "selected (Reduce): ",
                        &label_msg,
                    );
                    if let Some((nonterm_info, local_id)) = self.get_rule_by_id(reduce_rule) {
                        if !nonterm_info.is_auto_generated() {
                            if let Some(prec_loc) = nonterm_info.rules[local_id].prec {
                                let op_label = DiagnosticLabel {
                                    location: prec_loc.location(),
                                    is_primary: false,
                                    message: "precedence of selected rule comes from here"
                                        .to_string(),
                                };
                                if !labels.contains(&op_label) {
                                    labels.push(op_label);
                                }
                            }
                        }
                    }
                }
                for &shift_rule in shift_rules {
                    self.push_rule_labels(
                        &mut labels,
                        shift_rule,
                        false,
                        "discarded (Shift): ",
                        &format!("discarded (Shift on {term_prose})"),
                    );
                }
                let notes = self.format_counterexamples(
                    counterexamples,
                    Some(*term),
                    CounterexampleDisplayMode::ResolvedConflict,
                );
                RenderedDiagnostic {
                    level: DiagnosticLevel::Note,
                    code,
                    title: format!(
                        "Shift/Reduce conflict on {term_prose} resolved as Reduce ({reason})"
                    ),
                    labels,
                    notes,
                    helps: vec![
                        "Precedence order is declared from lowest to highest via `%left`, `%right`, or `%precedence` (override per rule with `%prec`)"
                            .to_string(),
                    ],
                    allow_suggestion,
                    backtrace_notes: Vec::new(),
                }
            }
            Info::ShiftReduceConflictGLR {
                coverage,
                term,
                shift_rules,
                shift_rules_backtrace,
                reduce_rules,
                shift_reduce_order,
                counterexamples,
            } => {
                let term_prose = self.format_terminal_prose(*term);
                let has_ambiguous = evidence == DiagnosticLevel::Warning;
                let only_lookahead = !counterexamples.is_empty()
                    && counterexamples
                        .iter()
                        .all(|ce| matches!(ce, ConflictCounterexample::LookaheadConflict { .. }));

                let shift_primary = matches!(shift_reduce_order, ShiftReduceOrder::ShiftFirst);
                let labels =
                    self.shift_reduce_labels(&term_prose, shift_primary, shift_rules, reduce_rules);

                if brief {
                    let title = Self::conflict_summary(
                        &format!("Shift/Reduce on {term_prose}"),
                        if shift_primary {
                            "Shift first"
                        } else {
                            "Reduce first"
                        },
                        counterexamples,
                        reduce_rules.len() > 1,
                        *coverage,
                    );
                    return summary(title, labels);
                }

                let ambiguity = if has_ambiguous {
                    ": grammar is ambiguous"
                } else {
                    ""
                };
                let title = format!("Shift/Reduce conflict on {term_prose}{ambiguity}");
                let mut notes = self.format_counterexamples(
                    counterexamples,
                    Some(*term),
                    CounterexampleDisplayMode::ShiftReduce,
                );
                if notes.is_empty() {
                    // No example is available to show the order of the alternatives.
                    notes.push(if shift_primary {
                        format!("Parse order: shift {term_prose} before reducing.")
                    } else {
                        format!("Parse order: reduce before shifting {term_prose}.")
                    });
                    for &(r, _) in reduce_rules {
                        notes.push(format!("  reduce: `{}`", self.format_production_summary(r)));
                    }
                }

                Self::describe_coverage(*coverage, &mut notes);
                let helps = if has_ambiguous {
                    vec![
                        "Specify precedence or associativity with `%left`, `%right`, `%precedence`, or `%prec`.".into(),
                        "Reject invalid interpretations by returning `Err` from a reduce action.".into(),
                    ]
                } else if only_lookahead {
                    Vec::new()
                } else {
                    vec![
                        "Factor out the shared prefix to avoid checkpointing at this conflict."
                            .to_string(),
                    ]
                };

                let mut backtrace_notes = Vec::new();
                if !shift_rules_backtrace.is_empty() {
                    backtrace_notes.push("Backtrace for the shift rule:".to_string());
                    backtrace_notes.extend(shift_rules_backtrace.iter().cloned());
                }
                for (_, r_bt) in reduce_rules {
                    backtrace_notes.extend(r_bt.iter().cloned());
                }

                RenderedDiagnostic {
                    level,
                    code,
                    title,
                    labels,
                    notes,
                    helps,
                    allow_suggestion,
                    backtrace_notes,
                }
            }
            Info::ReduceReduceConflictGLR {
                coverage,
                terms,
                reduce_rules,
                counterexamples,
            } => {
                let terms_str = self.format_terminal_list(terms, 5);
                let has_ambiguous = evidence == DiagnosticLevel::Warning;
                let only_lookahead = !counterexamples.is_empty()
                    && counterexamples
                        .iter()
                        .all(|ce| matches!(ce, ConflictCounterexample::LookaheadConflict { .. }));

                let ambiguity = if has_ambiguous {
                    ": grammar is ambiguous"
                } else {
                    ""
                };
                let title = format!("Reduce/Reduce conflict on {terms_str}{ambiguity}");

                let mut labels = Vec::new();
                for (idx, &(reduce_rule, _)) in reduce_rules.iter().enumerate() {
                    let prefix = format!("{}. Reduce to ", idx + 1);
                    let lhs = self.nonterm_pretty_name(self.builder.rules[reduce_rule].rule.lhs);
                    self.push_rule_labels(
                        &mut labels,
                        reduce_rule,
                        idx == 0,
                        &prefix,
                        &format!("{prefix}`{lhs}`"),
                    );
                }

                if brief {
                    let order = match reduce_rules.as_slice() {
                        [(a, _), (b, _)]
                            if self.builder.rules[*a].rule.lhs
                                != self.builder.rules[*b].rule.lhs =>
                        {
                            let lhs =
                                |r: usize| self.nonterm_pretty_name(self.builder.rules[r].rule.lhs);
                            format!("{} before {}", lhs(*a), lhs(*b))
                        }
                        _ if self.has_take(reduce_rules.iter().map(|&(id, _)| id)) => {
                            "optional preference first".into()
                        }
                        _ => "earlier rule first".into(),
                    };
                    let title = Self::conflict_summary(
                        &format!("Reduce/Reduce on {terms_str}"),
                        &order,
                        counterexamples,
                        terms.len() > 1 || reduce_rules.len() > 2,
                        *coverage,
                    );
                    return summary(title, labels);
                }

                let rules: Vec<_> = reduce_rules.iter().map(|(r, _)| *r).collect();
                let mut notes = self.format_counterexamples(
                    counterexamples,
                    terms.first().copied(),
                    CounterexampleDisplayMode::ReduceReduce(&rules),
                );

                Self::describe_coverage(*coverage, &mut notes);
                let helps = if has_ambiguous {
                    vec![
                        "Assign rule priority with `%dprec` to select a production, or return `Err` from a reduce action to reject an invalid interpretation."
                            .to_string(),
                    ]
                } else if only_lookahead {
                    Vec::new()
                } else {
                    vec![
                        "Factor out the shared prefix to avoid checkpointing at this conflict."
                            .to_string(),
                    ]
                };

                let mut backtrace_notes = Vec::new();
                for (_, r_bt) in reduce_rules {
                    backtrace_notes.extend(r_bt.iter().cloned());
                }

                RenderedDiagnostic {
                    level,
                    code,
                    title,
                    labels,
                    notes,
                    helps,
                    allow_suggestion,
                    backtrace_notes,
                }
            }
        }
    }

    /// Apply the grammar's conflict policy independently of diagnostic verbosity.
    pub fn denies_conflict(&self, info: &Info) -> bool {
        info.is_glr_conflict()
            && (self.deny_conflicts
                || (self.deny_ambiguity
                    && info.glr_conflict_level() == Some(DiagnosticLevel::Warning)))
    }

    pub(super) fn denied_conflicts(&self) -> impl Iterator<Item = &Info> {
        self.infos
            .iter()
            .filter(|info| self.denies_conflict(info) && !self.is_info_allowed(info))
    }

    /// Errors that prevent parser generation after applying targeted allowances.
    pub fn render_conflict_errors(&self) -> Vec<RenderedDiagnostic> {
        self.denied_conflicts()
            .map(|info| self.render_info(info))
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use quote::quote;

    use super::*;

    fn build_grammar_from_tokens(tokens: proc_macro2::TokenStream) -> Grammar {
        let args = Grammar::parse_args(tokens).expect("parse_args failed");
        Grammar::arg_check_error(&args).expect("arg_check_error failed");
        let mut grammar = Grammar::from_grammar_args(args).expect("from_grammar_args failed");
        grammar.optimize(25);
        grammar.builder = grammar.create_builder().expect("create_builder failed");
        grammar.build_grammar();
        grammar
    }

    #[test]
    fn resolved_shift_reduce_shows_operator_names_and_parse_comparison() {
        let grammar = build_grammar_from_tokens(quote! {
            %tokentype char;
            %start E;
            %left '+';
            %left '*';

            E(i32) : E '+' e2=E { E + e2 }
                   | E '*' e2=E { E * e2 }
                   | '1' {{ 1 }}
                   ;
        });

        let rendered: Vec<RenderedDiagnostic> = grammar
            .infos
            .iter()
            .map(|i| grammar.render_info(i))
            .collect();

        let shift_won = rendered
            .iter()
            .find(|d| d.title.contains("resolved as Shift"))
            .expect("expected Shift-won resolved diagnostic");
        let shift_text = shift_won.format_plain(false);
        assert!(
            shift_text.contains("'*' > '+' precedence"),
            "unexpected shift-won text:\n{shift_text}"
        );
        assert!(
            !shift_text.contains("`'*'`"),
            "char literal should not be double-quoted with backticks:\n{shift_text}"
        );
        assert!(
            shift_text.contains("parsed as") && shift_text.contains("`E '+' (E '*' E)`"),
            "unexpected shift-won text:\n{shift_text}"
        );
        assert!(
            shift_text.contains("instead of") && shift_text.contains("`(E '+' E) '*' E`"),
            "unexpected shift-won text:\n{shift_text}"
        );
        // Should never leak raw internal numeric precedence indices like "precedence: 1".
        assert!(!shift_text.contains("precedence: 0"));
        assert!(!shift_text.contains("precedence: 1"));

        let reduce_won = rendered
            .iter()
            .find(|d| d.title.contains("resolved as Reduce") && d.title.contains("'+'"))
            .expect("expected Reduce-won resolved diagnostic on '+'");
        let reduce_text = reduce_won.format_plain(false);
        assert!(
            reduce_text.contains("'*' > '+' precedence or `%left`"),
            "unexpected reduce-won text:\n{reduce_text}"
        );
        assert!(
            reduce_text.contains("`(E '*' E) '+' E`"),
            "unexpected reduce-won text:\n{reduce_text}"
        );
        assert!(
            reduce_text.contains("`(E '+' E) '+' E`"),
            "unexpected reduce-won text:\n{reduce_text}"
        );
    }

    #[test]
    fn resolved_reduce_reduce_dprec_shows_parsed_as_and_instead_of() {
        let grammar = build_grammar_from_tokens(quote! {
            %tokentype char;
            %start S;

            S(i32) : A { A } | B { B };
            A(i32) : 'a' 'b' %dprec 1 { 1 };
            B(i32) : 'a' 'b' %dprec 2 { 2 };
        });

        let rr = grammar
            .infos
            .iter()
            .find(|i| matches!(i, Info::ReduceReduceConflictResolved { .. }))
            .expect("expected resolved R/R diagnostic");
        let text = grammar.render_info(rr).format_plain(false);
        assert!(
            text.contains("resolved as Reduce (`%dprec` 2 > 1)"),
            "text:\n{text}"
        );
        assert!(text.contains("on `eof`"), "text:\n{text}");
        assert!(text.contains("parsed as"), "text:\n{text}");
        assert!(text.contains("instead of"), "text:\n{text}");
        assert!(text.contains("`B('a' 'b')`"), "text:\n{text}");
        assert!(text.contains("`A('a' 'b')`"), "text:\n{text}");
    }

    #[test]
    fn unused_large_terminal_class_is_truncated_and_hides_internal_class_name() {
        let grammar = build_grammar_from_tokens(quote! {
            %tokentype Token;
            %start S;
            %token a Token::A;
            %token u1 Token::U1;
            %token u2 Token::U2;
            %token u3 Token::U3;
            %token u4 Token::U4;
            %token u5 Token::U5;
            %token u6 Token::U6;
            %token u7 Token::U7;

            S : a;
        });

        let unused = grammar
            .warnings
            .iter()
            .find(|w| matches!(w, Warning::UnusedTerminals { .. }))
            .expect("expected UnusedTerminals warning");
        let rendered = grammar.render_warning(unused);
        assert!(
            !rendered.title.contains("TerminalClass"),
            "should not expose internal TerminalClass in title: {}",
            rendered.title
        );
        assert!(
            rendered.title.contains("...") && rendered.title.contains("7 entries"),
            "expected truncated summary with count: {}",
            rendered.title
        );
        // `%allow` suggestion still uses the stable `TerminalClassN` target.
        assert!(
            rendered
                .allow_suggestion
                .as_deref()
                .unwrap_or("")
                .starts_with("%allow unused_terminals(")
        );
    }

    #[test]
    fn warning_and_optimization_messages_avoid_low_level_deleted_jargon() {
        let grammar = build_grammar_from_tokens(quote! {
            %tokentype char;
            %start S;

            S : Wrap;
            Wrap : 'a';
            Dead : 'a';
        });

        let warn_texts: Vec<String> = grammar
            .warnings
            .iter()
            .map(|w| grammar.render_warning(w).format_plain(false))
            .collect();
        assert!(
            warn_texts
                .iter()
                .any(|t| t.contains("Unreachable non-terminal `Dead`")),
            "warnings: {warn_texts:?}"
        );
        assert!(
            warn_texts
                .iter()
                .all(|t| !t.contains("NonTerminal deleted")),
            "warnings: {warn_texts:?}"
        );

        let info_texts: Vec<String> = grammar
            .infos
            .iter()
            .map(|i| grammar.render_info(i).format_plain(false))
            .collect();
        assert!(
            info_texts
                .iter()
                .any(|t| t.contains("Inlined trivial pass-through non-terminal `Wrap`")),
            "infos: {info_texts:?}"
        );
        assert!(
            info_texts
                .iter()
                .all(|t| !t.contains("NonTerminal deleted")),
            "infos: {info_texts:?}"
        );
    }
}
