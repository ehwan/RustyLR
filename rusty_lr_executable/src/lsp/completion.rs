use super::analysis::{Analysis, Production, Rule, Types};
use lsp_types::{
    CompletionItem, CompletionItemKind, CompletionResponse, CompletionTextEdit, Documentation,
    MarkupContent, MarkupKind, Position, Range, TextEdit,
};
use rusty_lr_parser::PatternArgs;
pub(crate) use rusty_lr_parser::error::ALLOW_DIAGNOSTICS;
use std::collections::{BTreeMap, BTreeSet};

use super::grammar::parse_args;
use super::position::Source;
use crate::lsp::hover;

pub(crate) const DIRECTIVES: &[&str] = &[
    "%token",
    "%merge",
    "%start",
    "%tokentype",
    "%error",
    "%errortype",
    "%location",
    "%left",
    "%right",
    "%precedence",
    "%optimize",
    "%allow",
    "%deny",
    "%moduleprefix",
];

/// Directives only valid inside a production rule line (after the `:` or `|`).
pub(crate) const PRODUCTION_DIRECTIVES: &[&str] = &["%prec", "%dprec"];

pub(crate) const SUBSTITUTION_VARIABLES: &[&str] = &[
    "$tokentype",
    "$location",
    "$allocator",
    "$error",
    "$errortype",
    "$moduleprefix",
];

/// Keywords that are only valid inside a ReduceAction block.
const REDUCE_ACTION_KEYWORDS: &[&str] = &["allocator", "Err"];

/// Keywords that are only valid outside a ReduceAction (production pattern / symbol list).
const PATTERN_KEYWORDS: &[&str] = &["error", "$sep"];

pub(crate) const SYNTAX_URL: &str = "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md";

#[derive(Clone, Copy, PartialEq, Eq)]
enum CompletionMode {
    None,
    Directive,
    Dollar,
    Location,
    AllowDiagnostic,
    Optimization,
    DenyDiagnostic,
    AllowTarget,
    StartNonTerminal,
    Symbol,
}

#[cfg(test)]
pub(super) fn completions(content: &str, position: Position) -> CompletionResponse {
    completions_in(&Source::new(content), position)
}

pub(super) fn completions_in(source: &Source, position: Position) -> CompletionResponse {
    let content = source.text();
    let offset = source.offset(position);
    let mode = completion_mode(content, offset);
    let whitespace_trigger = previous_char(content, offset).is_some_and(char::is_whitespace);
    let replace_range = replacement_range(source, offset, mode);

    let mut builder = CompletionBuilder::new(replace_range);
    if matches!(mode, CompletionMode::Symbol | CompletionMode::None)
        && sep_option_at(source, offset)
    {
        builder.keyword(
            "trailing",
            "optional final separator",
            keyword_documentation("$sep"),
        );
        return CompletionResponse::Array(builder.finish());
    }

    let parsed = source.analysis();
    // A directive or local binding request needs no rendered symbol list.
    let names = || {
        parsed
            .map(|args| CompletionNames::from_args(args, content))
            .unwrap_or_else(|| CompletionNames::from_text(content))
    };
    let line_variables = parsed
        .map(|args| variables_for_offset(args, content, offset))
        .unwrap_or_default();

    if let Some(bindings) = parsed.and_then(|args| args.merge_bindings_at(offset)) {
        if matches!(mode, CompletionMode::Dollar) {
            add_substitution_items(&mut builder, &names(), false);
        } else {
            for (label, ty) in bindings {
                if label.starts_with('@') == matches!(mode, CompletionMode::Location) {
                    builder.variable(
                        label,
                        &format!("{label}: {ty}"),
                        keyword_documentation("%merge"),
                    );
                }
            }
        }
        return CompletionResponse::Array(builder.finish());
    }

    match mode {
        CompletionMode::None => {}
        CompletionMode::Directive => match line_variables.location_type {
            LocationType::Outside => add_directive_items(&mut builder),
            LocationType::NonTerminalDefinition => {}
            LocationType::ProductionLine => {
                for directive in PRODUCTION_DIRECTIVES {
                    builder.keyword(
                        directive,
                        "production rule directive",
                        keyword_documentation(directive),
                    );
                }
            }
            LocationType::ReduceAction => {}
        },
        CompletionMode::Dollar => match line_variables.location_type {
            LocationType::Outside | LocationType::NonTerminalDefinition => {
                let in_token_type =
                    parsed.is_some_and(|args| {
                        args.token_types
                            .iter()
                            .any(|r| r.start <= offset && offset <= r.end)
                    }) || content[..offset].rfind(['%', ';']).is_some_and(|start| {
                        // An incomplete directive may have no parsed type yet.
                        is_directive_operand_context(&content[start..offset], "%tokentype")
                    });
                add_substitution_items(&mut builder, &names(), in_token_type);
            }
            LocationType::ProductionLine => {
                add_pattern_dollar_items(&mut builder);
            }
            LocationType::ReduceAction => {
                add_substitution_items(&mut builder, &names(), false);
                add_positional_value_items(&mut builder, &line_variables);
            }
        },
        CompletionMode::Location => match line_variables.location_type {
            LocationType::ReduceAction => {
                let (detail, documentation) = location_completion_info(parsed, "@$");
                builder.variable("@$", &detail, documentation);
                let (detail, documentation) = location_completion_info(parsed, "@0");
                builder.variable("@0", &detail, documentation);
                for variable in &line_variables.value_names {
                    let label = format!("@{variable}");
                    let (detail, documentation) = if let Some(reference) =
                        line_variables.value_references.get(variable)
                    {
                        (
                            hover::reduce_action_location_reference_detail(parsed.unwrap(), &label),
                            Some(hover::reduce_action_location_reference_documentation(
                                parsed.unwrap(),
                                &label,
                                Some(reference),
                            )),
                        )
                    } else {
                        (
                            "current production binding location".to_string(),
                            location_documentation(&label),
                        )
                    };
                    builder.variable(&label, &detail, documentation);
                }
                for index in 1..=line_variables.value_count {
                    let label = format!("@{index}");
                    let (detail, documentation) = if let Some(reference) =
                        line_variables.position_references.get(&index)
                    {
                        (
                            hover::reduce_action_location_reference_detail(parsed.unwrap(), &label),
                            Some(hover::reduce_action_location_reference_documentation(
                                parsed.unwrap(),
                                &label,
                                Some(reference),
                            )),
                        )
                    } else {
                        (
                            "positional location".to_string(),
                            location_documentation(&label),
                        )
                    };
                    builder.variable(&label, &detail, documentation);
                }
            }
            LocationType::Outside
            | LocationType::NonTerminalDefinition
            | LocationType::ProductionLine => {}
        },
        CompletionMode::Optimization => {
            if matches!(line_variables.location_type, LocationType::Outside) {
                for name in ["none", "balanced", "speed", "size"] {
                    builder.keyword(name, "optimization level", keyword_documentation(name));
                }
            }
        }
        CompletionMode::DenyDiagnostic => {
            if matches!(line_variables.location_type, LocationType::Outside) {
                for name in ["conflicts", "ambiguity"] {
                    builder.keyword(name, "conflict policy", keyword_documentation(name));
                }
            }
        }
        CompletionMode::AllowDiagnostic => match line_variables.location_type {
            LocationType::Outside => {
                // Only diagnostic names are valid after a top-level %allow directive.
                for diagnostic in ALLOW_DIAGNOSTICS {
                    builder.keyword(
                        diagnostic,
                        "diagnostic suppression name",
                        allow_diagnostic_documentation(diagnostic),
                    );
                }
            }
            LocationType::NonTerminalDefinition
            | LocationType::ProductionLine
            | LocationType::ReduceAction => {}
        },
        CompletionMode::AllowTarget => match line_variables.location_type {
            LocationType::Outside => {
                if let Some(diagnostic) = allow_target_diagnostic(line_prefix(content, offset)) {
                    if matches!(
                        diagnostic,
                        "unused_precedence" | "unused_associativity" | "unused_precedence_symbol"
                    ) {
                        // Include precedence-only names and literal terminals.
                        if let Some(args) = parsed {
                            for (directive, members) in &args.precedences {
                                for member in members {
                                    builder.keyword(
                                        member,
                                        "precedence level",
                                        keyword_documentation(directive),
                                    );
                                }
                            }
                        } else {
                            // An unclosed '(' prevents tokenizing the document.
                            // Omit the incomplete directive for this request.
                            let start = offset - line_prefix(content, offset).len();
                            let end = content[offset..]
                                .find(['\r', '\n'])
                                .map_or(content.len(), |n| offset + n);
                            if let Ok(args) =
                                parse_args(&format!("{}{}", &content[..start], &content[end..]))
                            {
                                for (_, _, members) in args.precedences {
                                    for member in members {
                                        builder.keyword(
                                            &member.to_string_repr(),
                                            "precedence level",
                                            None,
                                        );
                                    }
                                }
                            }
                        }
                    } else {
                        add_allow_target_items(&mut builder, &names(), diagnostic);
                    }
                }
            }
            LocationType::NonTerminalDefinition
            | LocationType::ProductionLine
            | LocationType::ReduceAction => {}
        },
        CompletionMode::StartNonTerminal => match line_variables.location_type {
            LocationType::Outside => add_nonterminal_items(&mut builder, &names()),
            LocationType::NonTerminalDefinition
            | LocationType::ProductionLine
            | LocationType::ReduceAction => {}
        },
        CompletionMode::Symbol => match line_variables.location_type {
            LocationType::ReduceAction => {
                let local = parsed
                    .and_then(|args| args.action_local(offset))
                    .and_then(|r| content.get(r))
                    .map(|s| s.strip_prefix("r#").unwrap_or(s));
                for (name, ty) in &line_variables.value_types {
                    if local == Some(name.strip_prefix("r#").unwrap_or(name)) {
                        continue;
                    }
                    if let Some(reference) = line_variables.value_references.get(name) {
                        if reference.valueless {
                            continue;
                        }
                        builder.variable(
                            name,
                            &hover::reduce_action_binding_detail(name, ty),
                            Some(hover::reduce_action_binding_reference_documentation(
                                name, reference,
                            )),
                        );
                    } else {
                        builder.variable(
                            name,
                            &hover::reduce_action_binding_detail(name, ty),
                            Some(hover::reduce_action_binding_documentation(name, ty)),
                        );
                    }
                }
                for keyword in REDUCE_ACTION_KEYWORDS {
                    if local == Some(*keyword) || line_variables.value_types.contains_key(*keyword)
                    {
                        continue;
                    }
                    let (detail, documentation) = keyword_completion_info(parsed, keyword);
                    builder.keyword(keyword, &detail, documentation);
                }
            }
            LocationType::ProductionLine => {
                add_symbol_items(&mut builder, &names());
                add_pattern_keyword_items(&mut builder, parsed);
                if parsed.is_some_and(|args| {
                    args.rules
                        .iter()
                        .flat_map(|r| &r.rule_lines)
                        .flat_map(|l| &l.tokens)
                        .any(|token| {
                            let end = token.range.end;
                            end > 0
                                && content
                                    .get(end..offset)
                                    .is_some_and(|gap| gap.trim().is_empty())
                        })
                }) {
                    // Insert the suffix without replacing the symbol to its left.
                    builder.range = Range::new(position, position);
                    for (label, detail) in [
                        ("{8}", "exactly eight occurrences"),
                        ("{2,4}", "two to four occurrences, greedy"),
                        ("{2,4}?", "two to four occurrences, lazy"),
                    ] {
                        builder.keyword(label, detail, Some(format!(
                            "Collect valued matches into a vector. Use a nested block for a numeric reduce action.\n\n[Counted repetition]({SYNTAX_URL}#counted-repetition)"
                        )));
                    }
                }
            }
            LocationType::NonTerminalDefinition => {}
            LocationType::Outside => {
                if !whitespace_trigger {
                    add_directive_items(&mut builder);
                }
            }
        },
    }

    CompletionResponse::Array(builder.finish())
}

fn keyword_completion_info(args: Option<&Analysis>, keyword: &str) -> (String, Option<String>) {
    if let Some(args) = args {
        if let Some(documentation) = hover::reduce_action_variable_documentation(args, keyword) {
            let detail = hover::reduce_action_variable_detail(args, keyword)
                .unwrap_or_else(|| "RustyLR keyword".to_string());
            return (detail, Some(documentation));
        }
    }

    (
        "RustyLR keyword".to_string(),
        keyword_documentation(keyword),
    )
}

fn location_completion_info(args: Option<&Analysis>, label: &str) -> (String, Option<String>) {
    if let Some(args) = args {
        if let Some(documentation) = hover::reduce_action_variable_documentation(args, label) {
            let detail = hover::reduce_action_variable_detail(args, label)
                .unwrap_or_else(|| "current production location".to_string());
            return (detail, Some(documentation));
        }
    }

    (
        "current production location".to_string(),
        location_documentation(label),
    )
}

fn add_symbol_items(builder: &mut CompletionBuilder, names: &CompletionNames) {
    for (name, documentation) in &names.nonterminals {
        builder.nonterminal(name, documentation.clone());
    }
    for (name, documentation) in &names.terminals {
        builder.terminal(name, documentation.clone());
    }
}

fn add_nonterminal_items(builder: &mut CompletionBuilder, names: &CompletionNames) {
    for (name, documentation) in &names.nonterminals {
        builder.nonterminal(name, documentation.clone());
    }
}

fn add_directive_items(builder: &mut CompletionBuilder) {
    for directive in DIRECTIVES {
        builder.keyword(
            directive,
            "RustyLR directive",
            keyword_documentation(directive),
        );
    }
}

fn add_pattern_keyword_items(builder: &mut CompletionBuilder, args: Option<&Analysis>) {
    for keyword in PATTERN_KEYWORDS {
        let (detail, documentation) = keyword_completion_info(args, keyword);
        builder.keyword(keyword, &detail, documentation);
    }
}

fn add_pattern_dollar_items(builder: &mut CompletionBuilder) {
    builder.keyword(
        "$sep",
        "RustyLR pattern helper",
        keyword_documentation("$sep"),
    );
}

fn add_substitution_items(
    builder: &mut CompletionBuilder,
    names: &CompletionNames,
    in_token_type: bool,
) {
    for variable in SUBSTITUTION_VARIABLES {
        if in_token_type && *variable == "$allocator" {
            continue;
        }
        builder.variable(
            variable,
            "built-in RustCode substitution",
            substitution_documentation(variable),
        );
    }
    for (name, documentation) in &names.nonterminals {
        builder.variable(
            &format!("${name}"),
            "non-terminal production type",
            Some(format!(
                "Substitutes to the production type of non-terminal `{name}`.\n\n{documentation}\n\n[Variable substitution]({SYNTAX_URL}#variable-substitution)"
            )),
        );
    }
    for (name, documentation) in &names.terminals {
        builder.variable(
            &format!("${name}"),
            "terminal definition substitution",
            Some(format!(
                "Substitutes to the `%token` definition for terminal `{name}`.\n\n{documentation}\n\n[Variable substitution]({SYNTAX_URL}#variable-substitution)"
            )),
        );
    }
}

fn add_allow_target_items(
    builder: &mut CompletionBuilder,
    names: &CompletionNames,
    diagnostic: &str,
) {
    // A typo target is the unresolved spelling, never a declared symbol.
    if diagnostic == "substitution_typo" {
        return;
    }
    if diagnostic == "unused_conflict_allow" {
        for kind in ["shift_reduce_conflict", "reduce_reduce_conflict"] {
            builder.keyword(kind, "conflict kind", allow_diagnostic_documentation(kind));
        }
        return;
    }
    let target_kind = allow_target_kind(diagnostic);
    if target_kind.includes_nonterminals() {
        for (name, documentation) in &names.nonterminals {
            builder.nonterminal(name, documentation.clone());
        }
    }
    if target_kind.includes_terminals() {
        for (name, documentation) in &names.terminals {
            builder.terminal(name, documentation.clone());
        }
    }
    if target_kind.includes_builtin_symbols() {
        builder.keyword(
            "error",
            "reserved error-recovery terminal",
            keyword_documentation("error"),
        );
        builder.keyword(
            "$",
            "end-of-input terminal",
            Some(format!(
                "End-of-input terminal target for `%allow {diagnostic}($);`.\n\n[Diagnostic suppression]({SYNTAX_URL}#diagnostic-suppression)"
            )),
        );
    }
}

#[derive(Clone, Copy)]
enum AllowTargetKind {
    Global,
    NonTerminal,
    Terminal,
    Symbol,
    Any,
}

impl AllowTargetKind {
    fn includes_nonterminals(self) -> bool {
        matches!(self, AllowTargetKind::NonTerminal | AllowTargetKind::Any)
    }

    fn includes_terminals(self) -> bool {
        matches!(
            self,
            AllowTargetKind::Terminal | AllowTargetKind::Symbol | AllowTargetKind::Any
        )
    }

    fn includes_builtin_symbols(self) -> bool {
        matches!(self, AllowTargetKind::Symbol | AllowTargetKind::Any)
    }
}

fn allow_target_kind(diagnostic: &str) -> AllowTargetKind {
    match diagnostic {
        "deprecated_directive" => AllowTargetKind::Global,
        "nonterm_unreachable"
        | "nonterm_unproductive"
        | "ambiguous_repetition"
        | "binding_shadow"
        | "valueless_reference"
        | "empty_terminal_set"
        | "mixed_case_range"
        | "overlapping_set_items"
        | "ambiguous_binding"
        | "unused_binding"
        | "unused_prec_override"
        | "empty_alternative"
        | "nullable_list_item"
        | "list_allocator"
        | "unused_nonterm_data"
        | "optional_expanded"
        | "recursive_merge"
        | "unit_production_eliminated"
        | "redundant_rule_removed"
        | "reduce_reduce_conflict_resolved" => AllowTargetKind::NonTerminal,
        "unused_terminals" | "terminals_merged" => AllowTargetKind::Terminal,
        "shift_reduce_conflict_resolved" | "shift_reduce_conflict" | "reduce_reduce_conflict" => {
            AllowTargetKind::Symbol
        }
        _ => AllowTargetKind::Any,
    }
}

fn add_positional_value_items(builder: &mut CompletionBuilder, line_variables: &LineVariables) {
    for index in 1..=line_variables.value_count {
        let (detail, documentation) = if let Some(reference) =
            line_variables.position_references.get(&index)
        {
            if reference.valueless {
                continue;
            }
            (
                format!("${index}: {}", reference.ty),
                Some(hover::reduce_action_binding_reference_documentation(
                    &format!("${index}"),
                    reference,
                )),
            )
        } else {
            (
                "positional semantic value".to_string(),
                Some(format!(
                    "Semantic value of RHS symbol #{index} in the current production line.\n\nExample:\n\n```rustylr\nExpr : Expr plus Term {{ $1 }};\n```\n\n[Bison-style positional variables]({SYNTAX_URL}#3-bison-style-positional-variables)"
                )),
            )
        };
        builder.variable(&format!("${index}"), &detail, documentation);
    }
}

// Probe the grammar at the cursor. Counting commas in text would also
// count literal commas, bounds and arguments of nested patterns.
fn sep_option_at(source: &Source, offset: usize) -> bool {
    let content = source.text();
    let start = current_prefix_start(content, offset, false);
    let prefix = &content[..start];
    if !prefix.trim_end().ends_with(',') || !prefix.contains('$') {
        return false;
    }
    source.sep_option(offset, || probe_sep_option(prefix, &content[offset..]))
}

fn probe_sep_option(prefix: &str, suffix: &str) -> bool {
    let start = prefix.len();
    let mut probe = format!("{prefix}trailing");
    probe.push_str(suffix.trim_start_matches(is_ident_continue));
    let Ok(args) = parse_args(&probe).or_else(|_| parse_args(&format!("{prefix}trailing);")))
    else {
        return false;
    };
    let mut patterns: Vec<_> = args
        .rules
        .iter()
        .flat_map(|r| &r.rule_lines)
        .flat_map(|line| line.tokens.iter().map(|(_, p)| p))
        .collect();
    while let Some(pattern) = patterns.pop() {
        if let PatternArgs::Sep {
            trailing: Some(loc),
            ..
        } = pattern
            && args
                .span_manager
                .get_byterange(loc)
                .is_some_and(|r| r.start == start)
        {
            return true;
        }
        patterns.extend(hover::pattern_children(pattern));
    }
    false
}

fn completion_mode(content: &str, offset: usize) -> CompletionMode {
    let line_prefix = line_prefix(content, offset);
    if allow_target_diagnostic(line_prefix).is_some() {
        return CompletionMode::AllowTarget;
    }

    let prefix_start = current_prefix_start(content, offset, true);
    if prefix_start < offset {
        match content.as_bytes()[prefix_start] {
            b'%' => return CompletionMode::Directive,
            b'$' => return CompletionMode::Dollar,
            b'@' => return CompletionMode::Location,
            _ => {}
        }
    }

    let trimmed = line_prefix.trim_start();
    if is_directive_operand_context(trimmed, "%optimize") {
        return CompletionMode::Optimization;
    }
    if is_directive_operand_context(trimmed, "%deny") {
        return CompletionMode::DenyDiagnostic;
    }
    if is_directive_operand_context(trimmed, "%allow") {
        return CompletionMode::AllowDiagnostic;
    }
    if is_directive_operand_context(trimmed, "%start")
        || is_directive_operand_context(trimmed, "%merge")
    {
        return CompletionMode::StartNonTerminal;
    }
    if previous_char(content, offset).is_some_and(char::is_whitespace) && trimmed.starts_with('%') {
        return CompletionMode::None;
    }
    if trimmed.ends_with('%') {
        return CompletionMode::Directive;
    }
    if trimmed.ends_with('$') {
        return CompletionMode::Dollar;
    }
    if trimmed.ends_with('@') {
        return CompletionMode::Location;
    }

    CompletionMode::Symbol
}

fn allow_target_diagnostic(line_prefix: &str) -> Option<&str> {
    let rest = line_prefix.trim_start().strip_prefix("%allow")?;
    let rest = rest.trim_start();
    let diagnostic_end = rest.find(|ch: char| !is_ident_continue(ch))?;
    let diagnostic = &rest[..diagnostic_end];
    if diagnostic.is_empty() {
        return None;
    }

    let after_diagnostic = rest[diagnostic_end..].trim_start();
    let target_prefix = after_diagnostic.strip_prefix('(')?;
    if target_prefix.contains(')') {
        return None;
    }

    Some(diagnostic)
}

fn is_directive_operand_context(line_prefix: &str, directive: &str) -> bool {
    let Some(rest) = line_prefix.strip_prefix(directive) else {
        return false;
    };
    rest.chars()
        .next()
        .is_some_and(|ch| ch.is_whitespace() || ch == ';')
}

fn previous_char(content: &str, offset: usize) -> Option<char> {
    content[..offset.min(content.len())].chars().next_back()
}

fn replacement_range(source: &Source, offset: usize, mode: CompletionMode) -> Range {
    let include_sigils = matches!(
        mode,
        CompletionMode::Directive
            | CompletionMode::Dollar
            | CompletionMode::Location
            | CompletionMode::AllowTarget
    );
    let start = current_prefix_start(source.text(), offset, include_sigils);
    source.range(start..offset)
}

pub(crate) fn current_prefix_start(content: &str, offset: usize, include_sigils: bool) -> usize {
    let mut start = offset.min(content.len());
    while start > 0 {
        let Some(ch) = content[..start].chars().next_back() else {
            break;
        };
        if is_ident_continue(ch) || (include_sigils && matches!(ch, '$' | '@' | '%')) {
            start -= ch.len_utf8();
        } else {
            break;
        }
    }
    start
}

fn line_prefix(content: &str, offset: usize) -> &str {
    let offset = offset.min(content.len());
    let line_start = content[..offset]
        .rfind(['\r', '\n'])
        .map_or(0, |idx| idx + 1);
    &content[line_start..offset]
}

pub(crate) fn is_ident_continue(ch: char) -> bool {
    unicode_ident::is_xid_continue(ch)
}

#[derive(Default)]
struct CompletionNames {
    terminals: BTreeMap<String, String>,
    nonterminals: BTreeMap<String, String>,
}

impl CompletionNames {
    fn from_args(args: &Analysis, content: &str) -> Self {
        let mut names = CompletionNames::default();
        let types = args.types.as_ref();
        let token_type = types.map(|t| resolved_rust_type(Some(&t.token), t.boxed));
        for (terminal, _) in &args.terminals {
            let line = line_text(content, terminal.range.start);
            names.terminals.insert(
                terminal.name.clone(),
                terminal_documentation(&terminal.name, &line, token_type.as_ref()),
            );
        }
        for rule in &args.rules {
            let snippet = rule_definition_text(content, rule);
            let documentation = nonterminal_documentation(
                &rule.declaration.name,
                &snippet,
                types
                    .and_then(|t| t.nonterminal_type(&rule.declaration.name))
                    .map(|(ty, boxed)| resolved_rust_type(ty, boxed))
                    .as_ref(),
            );
            names
                .nonterminals
                .entry(rule.declaration.name.clone())
                .and_modify(|existing| {
                    existing.push_str("\n\n---\n\n");
                    existing.push_str(&documentation);
                })
                .or_insert(documentation);
        }
        names
    }

    fn from_text(content: &str) -> Self {
        let mut names = CompletionNames::default();
        let grammar = content
            .split_once("%%")
            .map_or(content, |(_, grammar)| grammar);

        for raw_line in grammar.split(['\r', '\n']) {
            let line = raw_line.trim_start();
            if let Some(rest) = line.strip_prefix("%token") {
                if let Some(name) = first_ident(rest) {
                    names
                        .terminals
                        .insert(name.to_string(), terminal_documentation(name, line, None));
                }
                continue;
            }

            if line.starts_with('%') {
                continue;
            }

            if let Some(colon_idx) = line.find(':') {
                let head = &line[..colon_idx];
                if let Some(name) = first_ident(head) {
                    names.nonterminals.insert(
                        name.to_string(),
                        nonterminal_documentation(name, line.trim(), None),
                    );
                }
            }
        }

        names
    }
}

struct ResolvedRustType {
    name: String,
    boxed: bool,
}

fn resolved_rust_type(ty: Option<&str>, boxed: bool) -> ResolvedRustType {
    let name = ty
        .map(|t| t.replace("__RustyLRAllocator", "A"))
        .filter(|ty| !ty.is_empty())
        .unwrap_or_else(|| "()".to_string());
    ResolvedRustType { name, boxed }
}

pub(super) fn line_text(content: &str, offset: usize) -> String {
    let start = content[..offset.min(content.len())]
        .rfind(['\r', '\n'])
        .map_or(0, |idx| idx + 1);
    let end = content[offset.min(content.len())..]
        .find(['\r', '\n'])
        .map_or(content.len(), |idx| offset + idx);
    content[start..end].trim().to_string()
}

pub(super) fn rule_definition_text(content: &str, rule: &Rule) -> String {
    let rule_start = rule.declaration.range.start;
    let start = content[..rule_start.min(content.len())]
        .rfind(['\r', '\n'])
        .map_or(0, |idx| idx + 1);
    let first_separator = rule.rule_lines.first().map(|line| line.range.start);
    let header_end = first_separator.unwrap_or(rule_start).min(content.len());
    let header = content[start..header_end].trim();
    let mut definition = String::new();
    definition.push_str(header);
    for (line_idx, line) in rule.rule_lines.iter().enumerate() {
        let tokens = rule_line_tokens_text(content, line);
        definition.push('\n');
        definition.push(' ');
        definition.push(if line_idx == 0 { ':' } else { '|' });
        if !tokens.is_empty() {
            definition.push(' ');
            definition.push_str(&tokens);
        }
    }
    definition.push_str("\n ;");
    definition
}

fn first_ident(text: &str) -> Option<&str> {
    let start = text.find(|ch: char| ch == '_' || unicode_ident::is_xid_start(ch))?;
    let rest = &text[start..];
    let end = rest
        .find(|ch: char| !is_ident_continue(ch))
        .unwrap_or(rest.len());
    Some(&rest[..end])
}

fn rule_line_tokens_text(content: &str, line: &Production) -> String {
    line.tokens
        .iter()
        .map(|token| content[token.range.clone()].trim())
        .collect::<Vec<_>>()
        .join(" ")
}

#[derive(Default)]
struct LineVariables {
    value_names: BTreeSet<String>,
    value_types: BTreeMap<String, String>,
    value_references: BTreeMap<String, ReduceActionReference>,
    position_references: BTreeMap<usize, ReduceActionReference>,
    value_count: usize,
    location_type: LocationType,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum LocationType {
    Outside,
    /// Cursor is in the non-terminal definition header before the first `:`.
    NonTerminalDefinition,
    /// Cursor is after the `:` or `|` separator and before the ReduceAction block.
    ProductionLine,
    /// Cursor is inside the `{ … }` ReduceAction block of a production rule line.
    ReduceAction,
}

impl Default for LocationType {
    fn default() -> Self {
        LocationType::Outside
    }
}

#[derive(Clone, Debug)]
pub(crate) struct ReduceActionReference {
    pub(crate) ty: String,
    // Locations are available even if the slot carries no semantic value.
    pub(crate) valueless: bool,
    pub(crate) production: String,
    pub(crate) marker: String,
    pub(crate) index: usize,
}

fn variables_for_offset(args: &Analysis, content: &str, offset: usize) -> LineVariables {
    let grammar = args.types.as_ref();
    for rule in &args.rules {
        match location_type_for_rule_header(rule, offset) {
            LocationType::NonTerminalDefinition => {
                return LineVariables {
                    location_type: LocationType::NonTerminalDefinition,
                    ..LineVariables::default()
                };
            }
            LocationType::Outside => {}
            LocationType::ProductionLine | LocationType::ReduceAction => unreachable!(),
        }

        for (line_idx, line) in rule.rule_lines.iter().enumerate() {
            let location_type = location_type_for_rule_line(line, offset);
            match location_type {
                LocationType::Outside => continue,
                LocationType::ProductionLine => {
                    return LineVariables {
                        location_type,
                        ..LineVariables::default()
                    };
                }
                LocationType::ReduceAction => {
                    let mut variables = LineVariables {
                        location_type,
                        ..LineVariables::default()
                    };
                    let token_references = grammar
                        .map(|grammar| {
                            production_token_references(content, rule, line_idx, grammar)
                        })
                        .unwrap_or_default();
                    for token in &line.tokens {
                        let pattern = &token.pattern;
                        variables.value_count += 1;
                        if let Some(reference) = token_references.get(variables.value_count - 1) {
                            variables
                                .position_references
                                .insert(variables.value_count, reference.clone());
                        }
                        if let Some(name) = &token.binding {
                            variables.value_names.insert(name.clone());
                            if let Some(reference) = token_references.get(variables.value_count - 1)
                            {
                                variables
                                    .value_types
                                    .insert(name.clone(), reference.ty.clone());
                                variables
                                    .value_references
                                    .insert(name.clone(), reference.clone());
                            }
                        } else {
                            collect_default_bindings(pattern, &mut variables.value_names);
                            if let (Some(grammar), Some(reference)) =
                                (grammar, token_references.get(variables.value_count - 1))
                            {
                                collect_default_binding_types(
                                    grammar,
                                    pattern,
                                    &mut variables.value_types,
                                );
                                collect_default_binding_references(
                                    pattern,
                                    reference,
                                    &mut variables.value_references,
                                );
                            }
                        }
                    }
                    return variables;
                }
                LocationType::NonTerminalDefinition => unreachable!(),
            }
        }
    }

    LineVariables::default()
}

pub(crate) fn location_type_for_offset(args: &Analysis, offset: usize) -> LocationType {
    for rule in &args.rules {
        match location_type_for_rule_header(rule, offset) {
            LocationType::Outside => {}
            location_type => return location_type,
        }

        for line in &rule.rule_lines {
            match location_type_for_rule_line(line, offset) {
                LocationType::Outside => {}
                location_type => return location_type,
            }
        }
    }

    LocationType::Outside
}

pub(crate) fn reduce_action_binding_reference_for_offset(
    args: &Analysis,
    content: &str,
    offset: usize,
    name: &str,
) -> Option<ReduceActionReference> {
    let variables = variables_for_offset(args, content, offset);
    match variables.location_type {
        LocationType::ReduceAction => variables.value_references.get(name).cloned(),
        LocationType::Outside
        | LocationType::NonTerminalDefinition
        | LocationType::ProductionLine => None,
    }
}

pub(crate) fn reduce_action_positional_reference_for_offset(
    args: &Analysis,
    content: &str,
    offset: usize,
    index: usize,
) -> Option<ReduceActionReference> {
    let variables = variables_for_offset(args, content, offset);
    match variables.location_type {
        LocationType::ReduceAction => variables.position_references.get(&index).cloned(),
        LocationType::Outside
        | LocationType::NonTerminalDefinition
        | LocationType::ProductionLine => None,
    }
}

fn location_type_for_rule_header(rule: &Rule, offset: usize) -> LocationType {
    if let Some(first) = rule.rule_lines.first()
        && (rule.declaration.range.start..first.range.start).contains(&offset)
    {
        LocationType::NonTerminalDefinition
    } else {
        LocationType::Outside
    }
}

pub(super) fn location_type_for_rule_line(line: &Production, offset: usize) -> LocationType {
    if line
        .action
        .as_ref()
        .is_some_and(|range| range.contains(&offset))
    {
        LocationType::ReduceAction
    } else if line.range.contains(&offset) {
        LocationType::ProductionLine
    } else {
        LocationType::Outside
    }
}

fn production_token_references(
    content: &str,
    rule: &Rule,
    line_idx: usize,
    grammar: &Types,
) -> Vec<ReduceActionReference> {
    let line = &rule.rule_lines[line_idx];
    let separator = if line_idx == 0 { ':' } else { '|' };
    let mut production = format!("{} {separator}", rule.declaration.name);
    let mut token_spans = Vec::new();
    for token in &line.tokens {
        let pattern = &token.pattern;
        let token_text = content[token.binding_start..token.range.end].trim();
        if token_text.is_empty() {
            continue;
        }
        production.push(' ');
        let start = production.chars().count();
        production.push_str(token_text);
        let width = token_text.chars().count().max(1);
        let valueless = matches!(pattern, PatternArgs::Ident(name)
            if matches!(grammar.nonterminal_type(name.value()), Some((None, _))));
        token_spans.push((
            start,
            width,
            hover::pattern_final_type(grammar, pattern),
            valueless,
        ));
    }

    token_spans
        .into_iter()
        .enumerate()
        .map(
            |(idx, (start, width, ty, valueless))| ReduceActionReference {
                ty,
                valueless,
                production: production.clone(),
                marker: format!("{}{}", " ".repeat(start), "^".repeat(width)),
                index: idx + 1,
            },
        )
        .collect()
}

fn collect_default_binding_types(
    grammar: &Types,
    pattern: &PatternArgs,
    bindings: &mut BTreeMap<String, String>,
) {
    match pattern {
        PatternArgs::Ident(ident) => {
            bindings.insert(
                ident.value().clone(),
                hover::pattern_final_type(grammar, pattern),
            );
        }
        PatternArgs::Counted { base, .. } => {
            let mut names = BTreeSet::new();
            collect_default_bindings(base, &mut names);
            for name in names {
                bindings.insert(name, hover::pattern_final_type(grammar, pattern));
            }
        }
        PatternArgs::Plus { base, .. }
        | PatternArgs::Star { base, .. }
        | PatternArgs::Question { base, .. } => {
            collect_default_binding_types(grammar, base, bindings);
        }
        PatternArgs::Minus { base, exclude } => {
            collect_default_binding_types(grammar, base, bindings);
            collect_default_binding_types(grammar, exclude, bindings);
        }
        PatternArgs::Sep { base, .. } => {
            collect_default_binding_types(grammar, base, bindings);
        }
        PatternArgs::Exclamation { .. }
        | PatternArgs::Group { .. }
        | PatternArgs::TerminalSet(_)
        | PatternArgs::Byte(_)
        | PatternArgs::ByteString(_)
        | PatternArgs::Char(_)
        | PatternArgs::String(_) => {}
    }
}

fn collect_default_binding_references(
    pattern: &PatternArgs,
    reference: &ReduceActionReference,
    bindings: &mut BTreeMap<String, ReduceActionReference>,
) {
    match pattern {
        PatternArgs::Ident(ident) => {
            bindings.insert(ident.value().clone(), reference.clone());
        }
        PatternArgs::Plus { base, .. }
        | PatternArgs::Counted { base, .. }
        | PatternArgs::Star { base, .. }
        | PatternArgs::Question { base, .. } => {
            collect_default_binding_references(base, reference, bindings);
        }
        PatternArgs::Minus { base, exclude } => {
            collect_default_binding_references(base, reference, bindings);
            collect_default_binding_references(exclude, reference, bindings);
        }
        PatternArgs::Sep { base, .. } => {
            collect_default_binding_references(base, reference, bindings);
        }
        PatternArgs::Exclamation { .. }
        | PatternArgs::Group { .. }
        | PatternArgs::TerminalSet(_)
        | PatternArgs::Byte(_)
        | PatternArgs::ByteString(_)
        | PatternArgs::Char(_)
        | PatternArgs::String(_) => {}
    }
}

fn collect_default_bindings(pattern: &PatternArgs, names: &mut BTreeSet<String>) {
    match pattern {
        PatternArgs::Ident(ident) => {
            names.insert(ident.value().clone());
        }
        PatternArgs::Plus { base, .. }
        | PatternArgs::Counted { base, .. }
        | PatternArgs::Star { base, .. }
        | PatternArgs::Question { base, .. }
        | PatternArgs::Exclamation { base, .. } => {
            collect_default_bindings(base, names);
        }
        PatternArgs::Minus { base, exclude } => {
            collect_default_bindings(base, names);
            collect_default_bindings(exclude, names);
        }
        PatternArgs::Sep { base, .. } => {
            collect_default_bindings(base, names);
        }
        PatternArgs::Group { .. }
        | PatternArgs::TerminalSet(_)
        | PatternArgs::Byte(_)
        | PatternArgs::ByteString(_)
        | PatternArgs::Char(_)
        | PatternArgs::String(_) => {}
    }
}

fn terminal_documentation(
    name: &str,
    definition: &str,
    rust_type: Option<&ResolvedRustType>,
) -> String {
    let type_line = type_line(rust_type);
    format!(
        "Terminal symbol `{name}`.\n\n{type_line}\n\nDefinition:\n\n```rustylr\n{definition}\n```\n\n[Token definition]({SYNTAX_URL}#token-definition-must-defined)"
    )
}

fn nonterminal_documentation(
    name: &str,
    definition: &str,
    rust_type: Option<&ResolvedRustType>,
) -> String {
    let type_line = type_line(rust_type);
    format!(
        "Non-terminal symbol `{name}`.\n\n{type_line}\n\nDefinition:\n\n```rustylr\n{definition}\n```\n\n[Production rules]({SYNTAX_URL}#production-rules)"
    )
}

fn type_line(rust_type: Option<&ResolvedRustType>) -> String {
    match rust_type {
        Some(rust_type) if rust_type.boxed => format!("Rust type: `{}` (boxed)", rust_type.name),
        Some(rust_type) => format!("Rust type: `{}`", rust_type.name),
        None => "Rust type: unavailable until the grammar parses successfully.".to_string(),
    }
}

pub(crate) fn keyword_documentation(label: &str) -> Option<String> {
    let documentation = match label {
        "%token" => format!(
            "Defines a terminal symbol and the Rust pattern that recognizes it. The first matching `%token` declaration wins.\n\nExample:\n\n```rustylr\n%token num Token::Num(_);\n```\n\n[Token definition]({SYNTAX_URL}#token-definition-must-defined)"
        ),
        "%start" => format!(
            "Declares a start non-terminal for parser generation.\n\nExample:\n\n```rustylr\n%start Expr;\n```\n\n[Start symbol]({SYNTAX_URL}#start-symbol-must-defined)"
        ),
        "%tokentype" => format!(
            "Sets the Rust type used as the parser's input terminal token type. All contexts share this type, so it cannot depend on `$allocator`.\n\nExample:\n\n```rustylr\n%tokentype Token;\n```\n\n[Token type]({SYNTAX_URL}#token-type-must-defined)"
        ),
        "%merge" => format!("Combine reductions of one nonterminal at the same span and stack prefix.\n\n```rustylr\n%merge Expr {{ lhs.combine(rhs) }};\n```\n\n[Merge actions]({SYNTAX_URL}#merge)"),
        "%error" | "%errortype" => format!(
            "Sets the custom error type returned by reduce actions.\n\nExample:\n\n```rustylr\n%error String;\n```\n\n[Error type]({SYNTAX_URL}#error-type-optional)"
        ),
        "%location" => format!(
            "Sets the source-location type used by `@...` location bindings.\n\nExamples:\n\n```rustylr\n%location Span;\nExpr : left=Expr plus right=Term {{ report_span(@left, @right); left + right }};\n```\n\n[Location tracking]({SYNTAX_URL}#location-tracking)"
        ),
        "%left" => format!(
            "Declares left-associative operator precedence for one or more terminals.\n\nExample:\n\n```rustylr\n%left plus minus;\n```\n\n[Operator precedence]({SYNTAX_URL}#operator-precedence)"
        ),
        "%right" => format!(
            "Declares right-associative operator precedence for one or more terminals.\n\nExample:\n\n```rustylr\n%right caret;\n```\n\n[Operator precedence]({SYNTAX_URL}#operator-precedence)"
        ),
        "%precedence" => format!(
            "Declares precedence without associativity.\n\nExample:\n\n```rustylr\n%precedence unary_minus;\n```\n\n[Operator precedence]({SYNTAX_URL}#operator-precedence)"
        ),
        "%prec" => format!(
            "Overrides the precedence of a specific production line.\n\nExample:\n\n```rustylr\nExpr : minus Expr %prec unary_minus {{ Expr }};\n```\n\n[Explicit precedence]({SYNTAX_URL}#explicit-precedence-prec)"
        ),
        "%dprec" => format!(
            "Assigns a production priority. When reductions compete, only those with the highest priority remain.\n\nExample:\n\n```rustylr\nExpr : Expr star Expr %dprec 2 {{ ... }};\n```\n\n[Rule priority]({SYNTAX_URL}#rule-priority)"
        ),
        "%optimize" | "none" | "balanced" | "size" | "speed" => format!(
            "Selects none, balanced (default), speed or size. All optimized modes can share compatible states after conflict resolution.\n\nExample:\n\n```rustylr\n%optimize none;\n```\n\n[Optimization levels]({SYNTAX_URL}#optimization-levels)"
        ),
        "%deny" | "conflicts" | "ambiguity" => format!(
            "Use `%deny conflicts;` to reject unresolved conflicts or `%deny ambiguity;` to reject only confirmed ambiguity. Apply `%allow` to exempt specific conflicts.\n\n[Conflict diagnostics]({SYNTAX_URL}#diagnostic-suppression)"
        ),
        "%allow" => format!(
            "Suppresses a RustyLR diagnostic globally or for a specific target.\n\nExample:\n\n```rustylr\n%allow unused_terminals(plus);\n```\n\n[Diagnostic suppression]({SYNTAX_URL}#diagnostic-suppression)"
        ),
        "%moduleprefix" => {
            "Internal directive used by RustyLR's own generated parser code. Most grammars should not use this directly.".to_string()
        }
        "error" => format!(
            "Reserved terminal used for panic-mode error recovery.\n\nExample:\n\n```rustylr\nBlock : lbrace error rbrace {{ recover() }};\n```\n\n[Panic-mode error recovery]({SYNTAX_URL}#panic-mode-error-recovery)"
        ),
        "$sep" => format!(
            "Pattern helper for separated repetition (`*`, `+`, `*?`, `+?`). Add `trailing` to allow one final separator after a nonempty list. Both patterns must consume input.\n\n```rustylr\nList : $sep(Item, comma, +, trailing);\n```\n\n[Repetition and lists]({SYNTAX_URL}#repetition-and-lists)"
        ),
        "allocator" => format!("The current context’s allocator. [Allocator]({SYNTAX_URL}#allocator-type-optional)"),
        // `Err` is a Rust stdlib variant, but the LSP provides grammar-aware context by
        // reflecting the `%error` type as `Result::Err(%error type)` in the detail string.
        "Err" => format!(
            "`Err` constructs the error variant returned from a reduce action's `Result<_, %error>`.\n\nExample:\n\n```rustylr\nExpr : num {{ Err(MyError::InvalidNumber)? }};\n```\n\n[Error type]({SYNTAX_URL}#error-type-optional)"
        ),
        _ => return None,
    };
    Some(documentation)
}

pub(crate) fn substitution_documentation(label: &str) -> Option<String> {
    let documentation = match label {
        "$tokentype" => "`$tokentype` substitutes to the type defined by `%tokentype`.",
        "$location" => "`$location` substitutes to the type defined by `%location`.",
        "$allocator" => {
            return Some(format!(
                "`$allocator` is the allocator type inferred by `Context::new_in`. It defaults to `Global` and cannot be used in `%tokentype`. Use `allocator` in an action to access the handle.\n\n```rustylr\nWord(Vec<char, $allocator>) : letters=['a'-'z']+ {{ letters }};\n```\n\n[Choosing an allocator]({SYNTAX_URL}#allocator-type-optional)"
            ));
        }
        "$error" => "`$error` substitutes to the configured reduce-action error type.",
        "$moduleprefix" => "`$moduleprefix` expands to the runtime path set by `%moduleprefix`.",
        "$errortype" => "`$errortype` is an alias for the configured reduce-action error type.",
        _ => return None,
    };
    Some(format!(
        "{documentation}\n\nExample:\n\n```rustylr\nRule($tokentype) : token {{ $tokentype }};\n```\n\n[Variable substitution]({SYNTAX_URL}#variable-substitution)"
    ))
}

pub(crate) fn location_documentation(label: &str) -> Option<String> {
    Some(format!(
        "`{label}` refers to a source-location value in the current reduce action.\n\nExamples:\n\n```rustylr\nExpr : left=Expr plus right=Term {{ println!(\"{{:?}}\", @left); }};\nExpr : Expr plus Term {{ println!(\"{{:?}}\", @1); }};\nExpr : Term {{ println!(\"{{:?}}\", @$); }};\n```\n\n[Location tracking]({SYNTAX_URL}#location-tracking)"
    ))
}

pub(crate) fn allow_diagnostic_documentation(name: &str) -> Option<String> {
    if name == "deprecated_directive" {
        return Some(format!(
            "Suppress warnings for obsolete directives with `%allow deprecated_directive;`.\n\n[Diagnostic names]({SYNTAX_URL}#valid-diagnostic-names)"
        ));
    }
    let entry = match name {
        "valueless_reference" => Some((
            "A positional reference reads a nonterminal that carries no semantic value.",
            "Pair",
            "Result types",
            "result-types",
        )),
        "empty_terminal_set" => Some((
            "No input token can match this terminal set.",
            "Letter",
            "Terminal sets",
            "terminal-sets",
        )),
        "mixed_case_range" => Some((
            "An ASCII range with an uppercase start and lowercase end includes punctuation.",
            "Letter",
            "Terminal sets",
            "terminal-sets",
        )),
        "overlapping_set_items" => Some((
            "Two entries of one set include the same terminal.",
            "Letter",
            "Terminal sets",
            "terminal-sets",
        )),
        "ambiguous_binding" => Some((
            "An action uses the last of several bindings with the same name. At least one is implicit.",
            "Pair",
            "Named variables",
            "named-variables",
        )),
        "unused_binding" => Some((
            "An explicit binding contributes neither a value nor a location to the action.",
            "Pair",
            "Named variables",
            "named-variables",
        )),
        "unused_conflict_allow" => Some((
            "A targeted conflict exception matches no unresolved conflict. Target the conflict kind.",
            "shift_reduce_conflict",
            "Diagnostic suppression",
            "diagnostic-suppression",
        )),
        "unused_associativity" => Some((
            "Precedence comparisons never needed to break a tie. Target any member of the level.",
            "Neg",
            "Operator precedence",
            "operator-precedence",
        )),
        "unused_precedence_symbol" => Some((
            "Other members of this precedence level were compared. Target the unused member.",
            "'-'",
            "Operator precedence",
            "operator-precedence",
        )),
        "unused_prec_override" => Some((
            "This alternative's explicit precedence was never compared. Target the enclosing nonterminal.",
            "Expr",
            "Explicit precedence",
            "explicit-precedence-prec",
        )),
        _ => None,
    };
    if let Some((description, target, section, anchor)) = entry {
        return Some(format!(
            "{description} Suppress it with `%allow {name}({target});`.\n\n[{section}]({SYNTAX_URL}#{anchor})"
        ));
    }
    if name == "empty_alternative" {
        return Some(format!(
            "An empty alternative between two `|` separators consumes no input. Suppress it with `%allow empty_alternative(S);`.\n\n[Production rules]({SYNTAX_URL}#production-rules)"
        ));
    }
    if name == "nullable_list_item" {
        return Some(format!(
            "A one-or-more separated list can match empty input when its item can. Suppress it with `%allow nullable_list_item(Args);`.\n\n[Repetition and lists]({SYNTAX_URL}#repetition-and-lists)"
        ));
    }
    if name == "unused_precedence" {
        return Some(format!(
            "No shift/reduce comparison used this level. Target any member to suppress the whole level, as in `%allow unused_precedence('+');`.\n\n[Operator precedence]({SYNTAX_URL}#operator-precedence)"
        ));
    }
    if name == "binding_shadow" {
        return Some(format!(
            "Warn when an alternative binds the same name explicitly more than once. Use distinct names or suppress the warning for a nonterminal with `%allow binding_shadow(Pair);`.\n\n[Named variables]({SYNTAX_URL}#named-variables)"
        ));
    }
    if name == "list_allocator" {
        return Some(format!(
            "Suppress the allocator warning for a forwarded list with `%allow list_allocator(Word);`. Use `Word(_)` to infer the context allocator.\n\n[Repetition and lists]({SYNTAX_URL}#repetition-and-lists)"
        ));
    }
    if name == "substitution_typo" {
        return Some(format!(
            "Suppress a possible typo in a `$name` substitution. Target the unresolved name without `$`, as in `%allow substitution_typo(tokentpye);`.\n\n[Substitution errors]({SYNTAX_URL}#substitution-errors)"
        ));
    }
    if name == "recursive_merge" {
        return Some(format!(
            "Suppress the cost note for merging recursive expressions.\n\n```rustylr\n%allow recursive_merge(Expr);\n```\n\n[Recursive merge costs]({SYNTAX_URL}#recursive-merge-costs)"
        ));
    }
    Some(format!(
        "Diagnostic suppression name `{name}`.\n\nExample:\n\n```rustylr\n%allow {name};\n%allow {name}(SomeTarget);\n```\n\n[Diagnostic suppression]({SYNTAX_URL}#diagnostic-suppression)"
    ))
}

pub(crate) fn markdown_documentation(value: String) -> Documentation {
    Documentation::MarkupContent(MarkupContent {
        kind: MarkupKind::Markdown,
        value,
    })
}

struct CompletionBuilder {
    range: Range,
    seen: BTreeSet<String>,
    items: Vec<CompletionItem>,
}

impl CompletionBuilder {
    fn new(range: Range) -> Self {
        CompletionBuilder {
            range,
            seen: BTreeSet::new(),
            items: Vec::new(),
        }
    }

    fn terminal(&mut self, label: &str, documentation: String) {
        self.push(
            label,
            CompletionItemKind::ENUM_MEMBER,
            "terminal symbol",
            Some(documentation),
        );
    }

    fn nonterminal(&mut self, label: &str, documentation: String) {
        self.push(
            label,
            CompletionItemKind::CLASS,
            "non-terminal symbol",
            Some(documentation),
        );
    }

    fn keyword(&mut self, label: &str, detail: &str, documentation: Option<String>) {
        self.push(label, CompletionItemKind::KEYWORD, detail, documentation);
    }

    fn variable(&mut self, label: &str, detail: &str, documentation: Option<String>) {
        self.push(label, CompletionItemKind::VARIABLE, detail, documentation);
    }

    fn push(
        &mut self,
        label: &str,
        kind: CompletionItemKind,
        detail: &str,
        documentation: Option<String>,
    ) {
        if !self.seen.insert(label.to_string()) {
            return;
        }

        self.items.push(CompletionItem {
            label: label.to_string(),
            kind: Some(kind),
            detail: Some(detail.to_string()),
            text_edit: Some(CompletionTextEdit::Edit(TextEdit {
                range: self.range,
                new_text: label.to_string(),
            })),
            documentation: documentation.map(markdown_documentation),
            ..Default::default()
        });
    }

    fn finish(self) -> Vec<CompletionItem> {
        self.items
    }
}
