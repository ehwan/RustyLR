use super::analysis::{Analysis, Declaration, Rule, Types};
use lsp_types::{Hover, HoverContents, MarkupContent, MarkupKind, Position};
use proc_macro2::{Group, TokenStream, TokenTree};
use rusty_lr_parser::{GrammarArgs, Location, PatternArgs, TerminalSetItem};
use std::collections::BTreeSet;
use std::ops::Range as ByteRange;
use std::str::FromStr;

use super::position::Source;
use crate::lsp::completion::{
    self, ALLOW_DIAGNOSTICS, DIRECTIVES, LocationType, PRODUCTION_DIRECTIVES,
    SUBSTITUTION_VARIABLES, SYNTAX_URL,
};

#[cfg(test)]
pub(super) fn hover(content: &str, position: Position) -> Option<Hover> {
    hover_in(&Source::new(content), position)
}

pub(super) fn hover_in(source: &Source, position: Position) -> Option<Hover> {
    let content = source.text();
    let offset = source.offset(position);
    let parsed = source.analysis();

    if let Some(args) = parsed {
        if let Some(mut bindings) = args.merge_bindings_at(offset) {
            let word = hover_word(content, offset).unwrap_or_default();
            let doc = completion::keyword_documentation("%merge")?;
            if let Some((label, ty)) = bindings.find(|(label, _)| *label == word) {
                return Some(markdown_hover(
                    source,
                    format!("### `{label}: {ty}`\n\n{doc}"),
                    None,
                ));
            }
            if matches!(content.as_bytes().get(offset), Some(b'{' | b'}')) {
                return Some(markdown_hover(source, doc, None));
            }
        }
        if let Some((name, range)) = args
            .eof_targets
            .iter()
            .find(|(_, range)| range.contains(&offset))
        {
            let doc = format!(
                "End-of-input terminal in `%allow {name}($);`. Conflicts on other terminals remain visible.\n\n[Diagnostic suppression]({SYNTAX_URL}#diagnostic-suppression)"
            );
            return Some(markdown_hover(source, doc, Some(range.clone())));
        }
        // Declarations have their own name spans. A hit can skip walking
        // every production to check for braces, patterns and action context.
        if let Some((range, doc)) = definition_at_offset(args, content, offset) {
            return Some(markdown_hover(source, doc, Some(range)));
        }

        if let Some((brace_range, doc)) = reduce_action_brace_at_offset(args, content, offset) {
            return Some(markdown_hover(source, doc, Some(brace_range)));
        }

        if let Some((pattern, range)) = pattern_at_offset(args, offset) {
            return Some(markdown_hover(
                source,
                pattern_documentation(args, pattern, content, &range),
                Some(range),
            ));
        }
    }

    let word = hover_word(content, offset)?;
    let location_type = parsed
        .map(|args| completion::location_type_for_offset(args, offset))
        .unwrap_or_default();
    let mut documentation = None;

    if let Some(args) = parsed
        && location_type != LocationType::ReduceAction
        && let Some((directive, items)) = args
            .precedences
            .iter()
            .find(|(_, items)| items.contains(&word))
    {
        documentation = Some(format!(
            "### Precedence Symbol `{word}`\n\nDeclared via:\n```rustylr\n{directive} {};\n```",
            items.join(" ")
        ));
    }

    if documentation.is_none() {
        if let Some(args) = parsed {
            documentation = match location_type {
                LocationType::ReduceAction => {
                    reduce_action_reference_documentation_for_word(args, content, offset, &word)
                        .or_else(|| reduce_action_variable_documentation(args, &word))
                }
                LocationType::Outside
                | LocationType::NonTerminalDefinition
                | LocationType::ProductionLine => None,
            };
        }
    }

    if documentation.is_none() {
        documentation = hover_word_documentation(&word, location_type);
    }

    if documentation.is_none() {
        documentation = directive_operand_documentation(content, offset, location_type);
    }

    let documentation = documentation?;
    Some(markdown_hover(source, documentation, None))
}

fn markdown_hover(source: &Source, value: String, range: Option<ByteRange<usize>>) -> Hover {
    Hover {
        contents: HoverContents::Markup(MarkupContent {
            kind: MarkupKind::Markdown,
            value,
        }),
        range: range.map(|range| source.range(range)),
    }
}

fn reduce_action_brace_at_offset(
    args: &Analysis,
    content: &str,
    offset: usize,
) -> Option<(ByteRange<usize>, String)> {
    for rule in &args.rules {
        for line in &rule.rule_lines {
            if let Some(action_range) = &line.braces {
                // Check start brace(s)
                if action_range.start < content.len()
                    && content.as_bytes()[action_range.start] == b'{'
                {
                    let start_brace_end = if action_range.start + 1 < action_range.end
                        && content.as_bytes()[action_range.start + 1] == b'{'
                    {
                        action_range.start + 2
                    } else {
                        action_range.start + 1
                    };
                    let start_brace_range = action_range.start..start_brace_end;
                    if start_brace_range.contains(&offset) {
                        return Some((start_brace_range, reduce_action_documentation()));
                    }
                }

                // Check end brace(s)
                if action_range.end > action_range.start && action_range.end <= content.len() {
                    if content.as_bytes()[action_range.end - 1] == b'}' {
                        let end_brace_start = if action_range.end - 2 >= action_range.start
                            && content.as_bytes()[action_range.end - 2] == b'}'
                        {
                            action_range.end - 2
                        } else {
                            action_range.end - 1
                        };
                        let end_brace_range = end_brace_start..action_range.end;
                        if end_brace_range.contains(&offset) {
                            return Some((end_brace_range, reduce_action_documentation()));
                        }
                    }
                }
            }
        }
    }
    None
}

fn reduce_action_documentation() -> String {
    format!(
        "### Reduce Action\n\nA block of Rust code executed when this production rule is reduced.\n\n[Reduce Actions]({}#reduceaction-optional)",
        SYNTAX_URL
    )
}

fn definition_at_offset(
    args: &Analysis,
    content: &str,
    offset: usize,
) -> Option<(ByteRange<usize>, String)> {
    let grammar = args.types.as_ref();
    for (terminal, _) in &args.terminals {
        if terminal.range.contains(&offset) {
            return Some((
                terminal.range.clone(),
                terminal_definition_documentation(grammar, content, terminal),
            ));
        }
    }
    for start in &args.starts {
        if start.range.contains(&offset) {
            return Some((
                start.range.clone(),
                start_symbol_documentation(args, grammar, content, start),
            ));
        }
    }
    for rule in &args.rules {
        if rule.declaration.range.contains(&offset) {
            return Some((
                rule.declaration.range.clone(),
                nonterminal_definition_documentation(args, content, rule),
            ));
        }
    }
    None
}

fn terminal_definition_documentation(
    grammar: Option<&Types>,
    content: &str,
    terminal: &Declaration,
) -> String {
    let name = &terminal.name;
    let type_line = grammar
        .map(token_type)
        .map(|ty| hover_type_line(Some(&ty)))
        .unwrap_or_else(unavailable_type_line);
    let definition = completion::line_text(content, terminal.range.start);
    format!(
        "**Terminal `{name}`**\n\n{type_line}\n\nDefined by `%token`:\n\n{}\n\n[Token definition]({SYNTAX_URL}#token-definition-must-defined)",
        definition_code_block(&definition)
    )
}

fn nonterminal_definition_documentation(args: &Analysis, content: &str, rule: &Rule) -> String {
    let name = &rule.declaration.name;
    let sets = args.grammar_sets(name);
    let type_line = args
        .types
        .as_ref()
        .and_then(|grammar| grammar.nonterminal_type(name))
        .and_then(|(ty, boxed)| rust_type(ty, boxed))
        .as_ref()
        .map(|ty| hover_type_line(Some(ty)))
        .unwrap_or_else(unavailable_type_line);
    let definition = completion::rule_definition_text(content, rule);
    format!(
        "**Non-terminal `{name}`**\n\n{type_line}{sets}\n\nDefined by production rule:\n\n{}\n\n[Production rules]({SYNTAX_URL}#production-rules)",
        definition_code_block(&definition)
    )
}

fn start_symbol_documentation(
    args: &Analysis,
    grammar: Option<&Types>,
    content: &str,
    start_name: &Declaration,
) -> String {
    let name = start_name.name.as_str();
    let sets = args.grammar_sets(name);
    let start_definition = completion::line_text(content, start_name.range.start);
    let type_line = grammar
        .and_then(|grammar| grammar.nonterminal_type(name))
        .and_then(|(ty, boxed)| rust_type(ty, boxed))
        .as_ref()
        .map(|ty| hover_type_line(Some(ty)))
        .unwrap_or_else(unavailable_type_line);
    let nonterminal_definition = args
        .rules
        .iter()
        .find(|rule| rule.declaration.name == name)
        .map(|rule| completion::rule_definition_text(content, rule));
    let nonterminal_section = nonterminal_definition.map_or_else(String::new, |definition| {
        format!(
            "\n\nNon-terminal definition:\n\n{}",
            definition_code_block(&definition)
        )
    });

    format!(
        "**Start symbol `{name}`**\n\n`%start` declares `{name}` as a start non-terminal for parser generation.\n\n{type_line}{sets}\n\nDefinition:\n\n{}{nonterminal_section}\n\n[Start symbol]({SYNTAX_URL}#start-symbol-must-defined)",
        definition_code_block(&start_definition)
    )
}

fn unavailable_type_line() -> String {
    "Final type: unavailable until the grammar parses successfully.".to_string()
}

pub(crate) fn reduce_action_variable_documentation(args: &Analysis, word: &str) -> Option<String> {
    match word {
        "data" => Some(data_documentation(args)),
        "allocator" => Some(format!(
            "### allocator ({})\n\nThe context allocator passed to generated collections. [Allocator]({SYNTAX_URL}#allocator-type-optional)",
            &args.actions.allocator
        )),
        "lookahead" => Some(lookahead_documentation(args)),
        "Err" => Some(err_variant_documentation(args)),
        "@0" | "@$" => Some(current_location_documentation(args, word)),
        _ => None,
    }
}

pub(crate) fn reduce_action_variable_detail(args: &Analysis, word: &str) -> Option<String> {
    match word {
        "data" => Some(format!("data: &mut {}", &args.actions.userdata)),
        "allocator" => Some(format!("allocator: {}", &args.actions.allocator)),
        "lookahead" => Some(format!("lookahead: &{}", &args.actions.token)),
        "Err" => Some(format!("Result::Err({})", &args.actions.error)),
        "@0" | "@$" => Some(format!("{word}: &mut {}", &args.actions.location)),
        _ => None,
    }
}

pub(crate) fn reduce_action_binding_detail(name: &str, ty: &str) -> String {
    format!("{name}: {ty}")
}

pub(crate) fn reduce_action_binding_documentation(name: &str, ty: &str) -> String {
    reduce_action_binding_documentation_impl(name, ty, None)
}

pub(crate) fn reduce_action_binding_reference_documentation(
    name: &str,
    reference: &completion::ReduceActionReference,
) -> String {
    reduce_action_binding_documentation_impl(name, &reference.ty, Some(reference))
}

fn reduce_action_binding_documentation_impl(
    name: &str,
    ty: &str,
    reference: Option<&completion::ReduceActionReference>,
) -> String {
    let reference_section = production_reference_section(reference);
    format!(
        "### `{}`\n\nSemantic value bound by the current production line.\n\nFinal type: `{}`{reference_section}\n\nExample:\n\n```rustylr\nExpr : left=Expr plus right=Term {{ left + right }};\n```\n\n[Named variables]({SYNTAX_URL}#named-variables)",
        reduce_action_binding_detail(name, ty),
        ty
    )
}

/// Documentation for `$name` inside a grammar context (type substitution, token definition, etc.).
///
/// `$name` is a **global** substitution variable:
/// - If `name` is defined via `%token name XXXX`, it substitutes to the token pattern `XXXX`.
/// - If `name` is a non-terminal rule, it substitutes to the production type of that rule.
/// This has nothing to do with named bindings (`left=Expr`) in the current production line.
pub(crate) fn dollar_name_substitution_documentation(
    args: &Analysis,
    content: &str,
    dollar_name: &str,
) -> Option<String> {
    let name = dollar_name.trim_start_matches('$');

    // Check %token definitions first (terminal substitution).
    if let Some((terminal, token_stream)) = args.terminals.iter().find(|(t, _)| t.name == name) {
        let definition_line = completion::line_text(content, terminal.range.start);
        return Some(format!(
            "### `{dollar_name}`\n\nSubstitutes to the `%token` match pattern for terminal `{name}`:\n\n```rustylr\n{definition_line}\n```\n\nExpands to: `{token_stream}`\n\n[Variable substitution]({SYNTAX_URL}#variable-substitution)"
        ));
    }

    // Check non-terminal rule definitions (production type substitution).
    if let Some(rule) = args.rules.iter().find(|r| r.declaration.name == name) {
        let prod_type = args
            .types
            .as_ref()
            .and_then(|g| g.nonterminal_type(name))
            .and_then(|(ts, _)| ts)
            .map(|ts| ts.to_string())
            .unwrap_or_else(|| "()".to_string());
        let definition_line = completion::line_text(content, rule.declaration.range.start);
        return Some(format!(
            "### `{dollar_name}`\n\nSubstitutes to the production type of non-terminal `{name}`: `{prod_type}`\n\n```rustylr\n{definition_line}\n```\n\n[Variable substitution]({SYNTAX_URL}#variable-substitution)"
        ));
    }

    None
}

pub(crate) fn reduce_action_location_reference_detail(args: &Analysis, label: &str) -> String {
    format!("{label}: {}", &args.actions.location)
}

pub(crate) fn reduce_action_location_reference_documentation(
    args: &Analysis,
    label: &str,
    reference: Option<&completion::ReduceActionReference>,
) -> String {
    let location_type = &args.actions.location;
    let reference_section = production_reference_section(reference);
    format!(
        "### `{label}: {location_type}`\n\nSource-location value for a referenced production token.{reference_section}\n\nExamples:\n\n```rustylr\nExpr : left=Expr plus right=Term {{ println!(\"{{:?}}\", @left); }};\nExpr : Expr plus Term {{ println!(\"{{:?}}\", @1); }};\n```\n\n[Location tracking]({SYNTAX_URL}#location-tracking)"
    )
}

fn production_reference_section(reference: Option<&completion::ReduceActionReference>) -> String {
    let Some(reference) = reference else {
        return String::new();
    };

    format!(
        "\n\nReferences RHS symbol #{}:\n\n```rustylr\n{}\n{}\n```",
        reference.index, reference.production, reference.marker
    )
}

fn reduce_action_reference_documentation_for_word(
    args: &Analysis,
    content: &str,
    offset: usize,
    word: &str,
) -> Option<String> {
    if let Some(name) = word.strip_prefix('@') {
        if name == "0" || name == "$" {
            return None;
        }
        if let Ok(index) = name.parse::<usize>() {
            return completion::reduce_action_positional_reference_for_offset(
                args, content, offset, index,
            )
            .map(|reference| {
                reduce_action_location_reference_documentation(args, word, Some(&reference))
            });
        }
        return completion::reduce_action_binding_reference_for_offset(args, content, offset, name)
            .map(|reference| {
                reduce_action_location_reference_documentation(args, word, Some(&reference))
            });
    }

    if let Some(name) = word.strip_prefix('$') {
        if let Ok(index) = name.parse::<usize>() {
            return completion::reduce_action_positional_reference_for_offset(
                args, content, offset, index,
            )
            .map(|reference| reduce_action_binding_reference_documentation(word, &reference));
        }
        // `$name` (non-numeric) is a GLOBAL substitution variable that expands to:
        // - the `%token name XXXX` pattern if `name` is a terminal, or
        // - the production type if `name` is a non-terminal.
        // It has no relation to local named bindings (`left=Expr`) in the current line.
        return dollar_name_substitution_documentation(args, content, word);
    }

    completion::reduce_action_binding_reference_for_offset(args, content, offset, word)
        .map(|reference| reduce_action_binding_reference_documentation(word, &reference))
}

fn data_documentation(args: &Analysis) -> String {
    let userdata_type = &args.actions.userdata;
    let definition_info = &args.actions.userdata_def;

    format!(
        "### `data: &mut {userdata_type}`{definition_info}\n\nMutable user-data binding available inside reduce actions.\n\nExample:\n\n```rustylr\nExpr : num {{ data.count += 1; num }};\n```\n\n[User data]({SYNTAX_URL}#4-user-data-data)"
    )
}

fn lookahead_documentation(args: &Analysis) -> String {
    let token_type = &args.actions.token;
    let definition_info = &args.actions.token_def;

    format!(
        "### `lookahead: &{token_type}`{definition_info}\n\nInspect the token that triggered this reduction.\n\nExample:\n\n```rustylr\nif let Some(term) = lookahead.to_term() {{ /* ... */ }}\n```\n\n[Inspecting the next token]({SYNTAX_URL}#advanced-glr-reduce-controls)"
    )
}

fn err_variant_documentation(args: &Analysis) -> String {
    let error_type = &args.actions.error;
    let definition_info = &args.actions.error_def;

    format!(
        "### `Result::Err({error_type})`{definition_info}\n\n`Err` constructs the error variant returned from a reduce action's `Result<_, {error_type}>`.\n\nExample:\n\n```rustylr\nExpr : num {{ Err(MyError::InvalidNumber)? }};\n```\n\n[Error type]({SYNTAX_URL}#error-type-optional)"
    )
}

fn current_location_documentation(args: &Analysis, label: &str) -> String {
    let location_type = &args.actions.location;
    let definition_info = &args.actions.location_def;

    format!(
        "### `{label}: &mut {location_type}`{definition_info}\n\nCurrent production source-location binding available inside reduce actions.\n\nExamples:\n\n```rustylr\nExpr : Term {{ println!(\"{{:?}}\", @$); }};\nExpr : {{ println!(\"{{:?}}\", @0); }};\n```\n\n[Location tracking]({SYNTAX_URL}#location-tracking)"
    )
}

fn grammar_type_name(items: &[(Location, TokenStream)], default: &str) -> String {
    let name = items
        .first()
        .map(|(_, ty)| ty.to_string())
        .filter(|ty| !ty.is_empty())
        .unwrap_or_else(|| default.to_string());
    normalize_path_spacing(&name)
}

fn normalize_path_spacing(name: &str) -> String {
    name.replace(":: ", "::").replace(" ::", "::")
}

pub(super) fn merge_value_type(
    args: &GrammarArgs,
    types: Option<&Types>,
    name: &str,
    stream: &TokenStream,
) -> String {
    // Resolve explicit declarations directly, even if an unrelated
    // production is incomplete. Only an inferred type needs the grammar.
    let declared = type_stream_name(&resolve_type_stream(args, stream.clone(), &mut Vec::new()));
    let declared = declared.strip_prefix("box ").unwrap_or(&declared);
    if declared == "_" {
        types
            .and_then(|g| g.nonterminal_type(name)?.0)
            .map(|ty| normalize_path_spacing(&ty.replace("__RustyLRAllocator", "A")))
            .unwrap_or_else(|| declared.to_owned())
    } else {
        declared.to_owned()
    }
}

// Except for lhs and rhs all merges have the same bindings.
fn merge_bindings(args: &GrammarArgs) -> Vec<(&'static str, String)> {
    let mut bindings = Vec::new();
    if args.merges.is_empty() {
        return bindings;
    }
    bindings.push(("allocator", resolved_allocator_type_name(args)));
    if !args.userdata_typename.is_empty() {
        let ty = resolved_userdata_type_name(args);
        bindings.extend([("lhs_data", ty.clone()), ("rhs_data", ty)]);
    }
    let token = resolve_provider_type_name(args, "tokentype").unwrap_or_else(|| "_".into());
    let token = token.strip_prefix("box ").unwrap_or(&token);
    bindings.push((
        "lookahead",
        format!("&{}<{token}>", default_module_type(args, "TerminalSymbol")),
    ));
    for label in ["@$", "@0"] {
        bindings.push((label, format!("&{}", resolved_location_type_name(args))));
    }
    bindings
}

pub(super) struct ActionTypes {
    pub merge: Vec<(&'static str, String)>,
    token: String,
    allocator: String,
    userdata: String,
    error: String,
    location: String,
    token_def: String,
    userdata_def: String,
    error_def: String,
    location_def: String,
}

impl ActionTypes {
    pub fn new(args: &GrammarArgs, types: Option<&Types>) -> Self {
        let token = types
            .map(|g| normalize_path_spacing(&g.token.replace("__RustyLRAllocator", "A")))
            .or_else(|| resolve_provider_type_name(args, "tokentype"))
            .unwrap_or_else(|| grammar_type_name(&args.token_typename, "()"));
        Self {
            token,
            merge: merge_bindings(args),
            allocator: resolved_allocator_type_name(args),
            userdata: resolved_userdata_type_name(args),
            error: resolved_error_type_name(args),
            location: resolved_location_type_name(args),
            token_def: type_definition("tokentype", &args.token_typename),
            userdata_def: type_definition("userdata", &args.userdata_typename),
            error_def: type_definition("error", &args.error_typename),
            location_def: type_definition("location", &args.location_typename),
        }
    }
}

fn resolved_allocator_type_name(args: &GrammarArgs) -> String {
    resolve_provider_type_name(args, "allocator").unwrap_or_else(|| "A".into())
}

fn resolved_userdata_type_name(args: &GrammarArgs) -> String {
    resolve_provider_type_name(args, "userdata")
        .unwrap_or_else(|| grammar_type_name(&args.userdata_typename, "()"))
}

fn resolved_error_type_name(args: &GrammarArgs) -> String {
    resolve_provider_type_name(args, "errortype").unwrap_or_else(|| {
        grammar_type_name(
            &args.error_typename,
            &default_module_type(args, "DefaultReduceActionError"),
        )
    })
}

fn resolved_location_type_name(args: &GrammarArgs) -> String {
    resolve_provider_type_name(args, "location").unwrap_or_else(|| {
        grammar_type_name(
            &args.location_typename,
            &default_module_type(args, "DefaultLocation"),
        )
    })
}

fn default_module_type(args: &GrammarArgs, type_name: &str) -> String {
    let module_prefix =
        resolve_provider_type_name(args, "moduleprefix").unwrap_or_else(|| "::rusty_lr".into());
    format!("{module_prefix}::{type_name}")
}

fn type_stream_name(ty: &TokenStream) -> String {
    normalize_path_spacing(&ty.to_string().replace("__RustyLRAllocator", "A"))
}

fn resolve_provider_type_name(args: &GrammarArgs, name: &str) -> Option<String> {
    resolve_provider_stream(args, name, &mut Vec::new()).map(|stream| type_stream_name(&stream))
}

fn resolve_provider_stream(
    args: &GrammarArgs,
    name: &str,
    stack: &mut Vec<String>,
) -> Option<TokenStream> {
    let stream = provider_stream(args, name)?;
    if stack.iter().any(|entry| entry == name) || stack.len() >= 100 {
        return None;
    }
    stack.push(name.to_string());
    let resolved = resolve_type_stream(args, stream, stack);
    stack.pop();
    Some(resolved)
}

fn provider_stream(args: &GrammarArgs, name: &str) -> Option<TokenStream> {
    match name {
        "moduleprefix" => args
            .module_prefix
            .first()
            .map(|(_, stream)| stream.clone())
            .or_else(|| token_stream_from_str("::rusty_lr")),
        "userdata" => args
            .userdata_typename
            .first()
            .map(|(_, stream)| stream.clone())
            .or_else(|| token_stream_from_str("()")),
        "allocator" => token_stream_from_str("A"),
        "errortype" | "error" => args
            .error_typename
            .first()
            .map(|(_, stream)| stream.clone())
            .or_else(|| token_stream_from_str("$moduleprefix::DefaultReduceActionError")),
        "location" => args
            .location_typename
            .first()
            .map(|(_, stream)| stream.clone())
            .or_else(|| token_stream_from_str("$moduleprefix::DefaultLocation")),
        "tokentype" => args
            .token_typename
            .first()
            .map(|(_, stream)| stream.clone()),
        _ => None,
    }
}

fn resolve_type_stream(
    args: &GrammarArgs,
    stream: TokenStream,
    stack: &mut Vec<String>,
) -> TokenStream {
    let mut resolved = TokenStream::new();
    let mut tokens = stream.into_iter().peekable();
    while let Some(token) = tokens.next() {
        match token {
            TokenTree::Punct(punct) if punct.as_char() == '$' => {
                if let Some(TokenTree::Ident(ident)) = tokens.peek() {
                    let ident_name = ident.to_string();
                    if let Some(substitution) = resolve_provider_stream(args, &ident_name, stack) {
                        resolved.extend(substitution);
                        tokens.next();
                        continue;
                    }
                }
                resolved.extend([TokenTree::Punct(punct)]);
            }
            TokenTree::Group(group) => {
                let delimiter = group.delimiter();
                let stream = resolve_type_stream(args, group.stream(), stack);
                resolved.extend([TokenTree::Group(Group::new(delimiter, stream))]);
            }
            token => resolved.extend([token]),
        }
    }
    resolved
}

fn token_stream_from_str(value: &str) -> Option<TokenStream> {
    TokenStream::from_str(value).ok()
}

fn type_definition(directive: &str, items: &[(Location, TokenStream)]) -> String {
    let Some((location, ty)) = items.first() else {
        return String::new();
    };
    if matches!(location, Location::CallSite) {
        return String::new();
    }

    format!("\n\nDefinition:\n```rustylr\n%{directive} {};\n```", ty)
}

fn hover_word(content: &str, offset: usize) -> Option<String> {
    let mut offset = offset.min(content.len());
    if offset < content.len() {
        let ch = content[offset..].chars().next()?;
        if ch == '@' || ch == '$' || ch == '%' {
            offset += ch.len_utf8();
        }
    }

    let start = completion::current_prefix_start(content, offset, true);
    let mut end = offset;
    while end < content.len() {
        let ch = content[end..].chars().next()?;
        if completion::is_ident_continue(ch) {
            end += ch.len_utf8();
        } else if ch == '$' && &content[start..end] == "@" {
            end += ch.len_utf8();
            break;
        } else if ch == '$' && &content[start..end] == "$" {
            end += ch.len_utf8();
            break;
        } else {
            break;
        }
    }
    if start == end {
        return None;
    }
    Some(content[start..end].to_string())
}

fn hover_word_documentation(word: &str, location_type: LocationType) -> Option<String> {
    match location_type {
        LocationType::Outside => {
            if DIRECTIVES.contains(&word)
                || matches!(
                    word,
                    "conflicts" | "ambiguity" | "none" | "speed" | "size" | "balanced"
                )
            {
                return completion::keyword_documentation(word);
            }
            if SUBSTITUTION_VARIABLES.contains(&word) {
                return completion::substitution_documentation(word);
            }
            if ALLOW_DIAGNOSTICS.contains(&word) {
                return completion::allow_diagnostic_documentation(word);
            }
        }
        LocationType::NonTerminalDefinition => {
            if SUBSTITUTION_VARIABLES.contains(&word) {
                return completion::substitution_documentation(word);
            }
        }
        LocationType::ProductionLine => {
            if PRODUCTION_DIRECTIVES.contains(&word) || matches!(word, "error" | "$sep") {
                return completion::keyword_documentation(word);
            }
        }
        LocationType::ReduceAction => {
            if matches!(word, "data" | "lookahead" | "allocator" | "Err") {
                return completion::keyword_documentation(word);
            }
            if SUBSTITUTION_VARIABLES.contains(&word) {
                return completion::substitution_documentation(word);
            }
            if word.starts_with('@') {
                return completion::location_documentation(word);
            }
        }
    }
    None
}

fn directive_operand_documentation(
    content: &str,
    offset: usize,
    location_type: LocationType,
) -> Option<String> {
    if matches!(location_type, LocationType::ReduceAction) {
        return None;
    }

    let offset = offset.min(content.len());
    let statement_start = directive_statement_start(content, offset);
    let statement_prefix = content[statement_start..offset].trim_start();

    let directives = if matches!(location_type, LocationType::ProductionLine) {
        PRODUCTION_DIRECTIVES
    } else {
        DIRECTIVES
    };

    for directive in directives {
        if is_directive_operand_prefix(statement_prefix, directive) {
            return completion::keyword_documentation(directive);
        }
    }

    None
}

fn directive_statement_start(content: &str, offset: usize) -> usize {
    let offset = offset.min(content.len());
    let previous_semicolon = content[..offset].rfind(';').map_or(0, |idx| idx + 1);
    let grammar_start = content[..offset].rfind("%%").map_or(0, |idx| idx + 2);
    previous_semicolon.max(grammar_start)
}

fn is_directive_operand_prefix(statement_prefix: &str, directive: &str) -> bool {
    let Some(rest) = statement_prefix.strip_prefix(directive) else {
        return false;
    };
    rest.chars()
        .next()
        .is_some_and(|ch| ch.is_whitespace() || ch == ';')
}

fn pattern_at_offset(args: &Analysis, offset: usize) -> Option<(&PatternArgs, ByteRange<usize>)> {
    for rule in &args.rules {
        for line in &rule.rule_lines {
            for token in &line.tokens {
                if token.range.contains(&offset) {
                    return Some((&token.pattern, token.range.clone()));
                }
            }
        }
    }
    None
}

fn pattern_documentation(
    args: &Analysis,
    pattern: &PatternArgs,
    content: &str,
    range: &ByteRange<usize>,
) -> String {
    if let Some(documentation) = identifier_pattern_documentation(args, pattern, content) {
        return documentation;
    }

    let pattern_text = content[range.clone()].trim();
    let grammar = &args.types;
    let pattern_type = grammar
        .as_ref()
        .and_then(|grammar| pattern_type(grammar, pattern));
    let type_line = hover_type_line(pattern_type.as_ref());
    let subterms = grammar
        .as_ref()
        .map(|grammar| subterm_documentation(args, grammar, pattern, content))
        .unwrap_or_default();
    let keyword = pattern_keyword_documentation(pattern);

    let mut documentation = format!("Pattern `{pattern_text}`.\n\n{type_line}");
    if !subterms.is_empty() {
        documentation.push_str("\n\n");
        documentation.push_str(&subterms);
    }
    if let Some(keyword) = keyword {
        documentation.push_str("\n\n---\n\n");
        documentation.push_str(&keyword);
    }
    documentation.push_str(&format!("\n\n[Patterns]({SYNTAX_URL}#patterns)"));
    documentation
}

fn identifier_pattern_documentation(
    args: &Analysis,
    pattern: &PatternArgs,
    content: &str,
) -> Option<String> {
    let PatternArgs::Ident(ident) = pattern else {
        return None;
    };

    let grammar = args.types.as_ref()?;
    nonterminal_symbol_documentation(args, grammar, content, ident.value(), true)
        .or_else(|| terminal_symbol_documentation(args, grammar, content, ident.value()))
        .or_else(|| pattern_keyword_documentation(pattern))
}

fn subterm_documentation(
    args: &Analysis,
    grammar: &Types,
    pattern: &PatternArgs,
    content: &str,
) -> String {
    let mut seen_nonterminals = BTreeSet::new();
    let mut seen_terminals = BTreeSet::new();
    let mut symbols = Vec::new();
    collect_symbol_documentation(
        args,
        grammar,
        pattern,
        content,
        &mut seen_nonterminals,
        &mut seen_terminals,
        &mut symbols,
    );

    let mut seen_syntax = BTreeSet::new();
    let mut syntax = Vec::new();
    collect_pattern_syntax(pattern, &mut seen_syntax, &mut syntax);

    let mut sections = Vec::new();
    if !symbols.is_empty() {
        sections.push(format!("Identifiers:\n\n{}", symbols.join("\n\n")));
    }
    if !syntax.is_empty() {
        sections.push(format!("Pattern syntax:\n\n{}", syntax.join("\n")));
    }
    sections.join("\n\n")
}

fn collect_symbol_documentation(
    args: &Analysis,
    grammar: &Types,
    pattern: &PatternArgs,
    content: &str,
    seen_nonterminals: &mut BTreeSet<String>,
    seen_terminals: &mut BTreeSet<String>,
    symbols: &mut Vec<String>,
) {
    match pattern {
        PatternArgs::Ident(ident) => {
            let name = ident.value();
            if let Some(symbol) =
                nonterminal_symbol_documentation(args, grammar, content, name, false)
                    .filter(|_| seen_nonterminals.insert(name.clone()))
            {
                symbols.push(symbol);
            } else if let Some(symbol) = terminal_symbol_documentation(args, grammar, content, name)
                .filter(|_| seen_terminals.insert(name.clone()))
            {
                symbols.push(symbol);
            }
        }
        PatternArgs::TerminalSet(terminal_set) => {
            for item in &terminal_set.items {
                match item {
                    TerminalSetItem::Terminal(ident) => {
                        let name = ident.value();
                        if let Some(symbol) =
                            terminal_symbol_documentation(args, grammar, content, name)
                                .filter(|_| seen_terminals.insert(name.clone()))
                        {
                            symbols.push(symbol);
                        }
                    }
                    TerminalSetItem::Range(first, last) => {
                        for ident in [first, last] {
                            let name = ident.value();
                            if let Some(symbol) =
                                terminal_symbol_documentation(args, grammar, content, name)
                                    .filter(|_| seen_terminals.insert(name.clone()))
                            {
                                symbols.push(symbol);
                            }
                        }
                    }
                    TerminalSetItem::Byte(_)
                    | TerminalSetItem::ByteRange(_, _)
                    | TerminalSetItem::Char(_)
                    | TerminalSetItem::CharRange(_, _) => {}
                }
            }
        }
        _ => {}
    }

    for child in pattern_children(pattern) {
        collect_symbol_documentation(
            args,
            grammar,
            child,
            content,
            seen_nonterminals,
            seen_terminals,
            symbols,
        );
    }
}

fn nonterminal_symbol_documentation(
    args: &Analysis,
    grammar: &Types,
    content: &str,
    name: &str,
    direct: bool,
) -> Option<String> {
    let rule = args
        .rules
        .iter()
        .find(|rule| rule.declaration.name == name)?;
    let (ty, boxed) = grammar.nonterminal_type(name)?;
    let type_line = hover_type_line(rust_type(ty, boxed).as_ref());
    // A compound pattern can mention many nonterminals. Keep its existing
    // summary compact, and show sets only for a direct identifier hover.
    let sets = if direct { args.grammar_sets(name) } else { "" };
    let definition = completion::rule_definition_text(content, rule);
    Some(format!(
        "**Non-terminal `{name}`**\n\n{type_line}{sets}\n\nDefinition:\n\n{}",
        definition_code_block(&definition)
    ))
}

fn terminal_symbol_documentation(
    args: &Analysis,
    grammar: &Types,
    content: &str,
    name: &str,
) -> Option<String> {
    let (terminal, _) = args
        .terminals
        .iter()
        .find(|(terminal, _)| terminal.name == name)?;
    let type_line = hover_type_line(Some(&token_type(grammar)));
    let definition = completion::line_text(content, terminal.range.start);
    Some(format!(
        "**Terminal `{name}`**\n\n{type_line}\n\nDefinition:\n\n{}",
        definition_code_block(&definition)
    ))
}

fn definition_code_block(definition: &str) -> String {
    format!("```rustylr\n{definition}\n```")
}

fn collect_pattern_syntax(
    pattern: &PatternArgs,
    seen: &mut BTreeSet<&'static str>,
    syntax: &mut Vec<String>,
) {
    if let Some(label) = pattern_syntax_label(pattern) {
        if seen.insert(label) {
            syntax.push(format!(
                "- `{label}`: {}",
                pattern_syntax_documentation(pattern)
            ));
        }
    }

    for child in pattern_children(pattern) {
        collect_pattern_syntax(child, seen, syntax);
    }
}

fn pattern_syntax_label(pattern: &PatternArgs) -> Option<&'static str> {
    match pattern {
        PatternArgs::Counted { bounds, lazy, .. } => {
            Some(match (bounds.is_single_literal(), lazy) {
                (true, false) => "A{n}",
                (true, true) => "A{n}?",
                (false, false) => "A{m,n}",
                (false, true) => "A{m,n}?",
            })
        }
        PatternArgs::Plus { lazy: false, .. } => Some("A+"),
        PatternArgs::Plus { lazy: true, .. } => Some("A+?"),
        PatternArgs::Star { lazy: false, .. } => Some("A*"),
        PatternArgs::Star { lazy: true, .. } => Some("A*?"),
        PatternArgs::Question { lazy: false, .. } => Some("A?"),
        PatternArgs::Question { lazy: true, .. } => Some("A??"),
        PatternArgs::Exclamation { .. } => Some("A!"),
        PatternArgs::TerminalSet(_) => Some("[...]"),
        PatternArgs::Group { .. } => Some("(...)"),
        PatternArgs::Minus { .. } => Some("A - B"),
        PatternArgs::Sep {
            trailing: Some(_), ..
        } => Some("$sep(A, Sep, ..., trailing)"),
        PatternArgs::Sep { .. } => Some("$sep(A, Sep, ...)"),
        PatternArgs::Ident(_)
        | PatternArgs::Byte(_)
        | PatternArgs::ByteString(_)
        | PatternArgs::Char(_)
        | PatternArgs::String(_) => None,
    }
}

pub(super) fn pattern_children(pattern: &PatternArgs) -> Vec<&PatternArgs> {
    match pattern {
        PatternArgs::Plus { base, .. }
        | PatternArgs::Counted { base, .. }
        | PatternArgs::Star { base, .. }
        | PatternArgs::Question { base, .. }
        | PatternArgs::Exclamation { base, .. } => vec![base.as_ref()],
        PatternArgs::Group { alternatives, .. } => alternatives.iter().flatten().collect(),
        PatternArgs::Minus { base, exclude } => vec![base.as_ref(), exclude.as_ref()],
        PatternArgs::Sep {
            base, delimiter, ..
        } => vec![base.as_ref(), delimiter.as_ref()],
        PatternArgs::Ident(_)
        | PatternArgs::TerminalSet(_)
        | PatternArgs::Byte(_)
        | PatternArgs::ByteString(_)
        | PatternArgs::Char(_)
        | PatternArgs::String(_) => Vec::new(),
    }
}

fn pattern_syntax_documentation(pattern: &PatternArgs) -> String {
    match pattern {
        PatternArgs::Ident(_) => {
            "Identifier pattern. It references a terminal or non-terminal symbol.".to_string()
        }
        PatternArgs::Counted { bounds, lazy, .. } => {
            let (min, max) = bounds.inclusive();
            let count = if min == max {
                format!("exactly {min}")
            } else {
                let order = if *lazy { "shortest first" } else { "longest first" };
                format!("{min} to {max} ({order})")
            };
            format!("Matches {count} occurrences. Collects values into a `Vec` in input order.")
        }
        PatternArgs::Plus { lazy: false, .. } => {
            "`A+` matches one or more repetitions of `A` (greedy / shift-first) and collects valued matches into a `Vec`."
                .to_string()
        }
        PatternArgs::Plus { lazy: true, .. } => {
            "`A+?` matches one or more repetitions of `A` (lazy / reduce-first) and collects valued matches into a `Vec`."
                .to_string()
        }
        PatternArgs::Star { lazy: false, .. } => {
            "`A*` matches zero or more repetitions of `A` (greedy / shift-first) and collects valued matches into a `Vec`."
                .to_string()
        }
        PatternArgs::Star { lazy: true, .. } => {
            "`A*?` matches zero or more repetitions of `A` (lazy / reduce-first) and collects valued matches into a `Vec`."
                .to_string()
        }
        PatternArgs::Question { lazy: false, .. } => {
            "`A?` matches zero or one `A` (greedy / shift-first) and maps valued matches to `Option<A>`."
                .to_string()
        }
        PatternArgs::Question { lazy: true, .. } => {
            "`A??` matches zero or one `A` (lazy / reduce-first) and maps valued matches to `Option<A>`."
                .to_string()
        }
        PatternArgs::Exclamation { .. } => {
            "`A!` matches `A` but discards its semantic value from the production.".to_string()
        }
        PatternArgs::TerminalSet(_) => {
            "Terminal set pattern. It matches one terminal from the set.".to_string()
        }
        PatternArgs::Group { .. } => {
            "Grouped pattern. Alternatives are matched as a nested pattern; valued children are returned as a single value or tuple."
                .to_string()
        }
        PatternArgs::Byte(_) => {
            "Byte literal pattern. It is available when `%tokentype` is `u8`.".to_string()
        }
        PatternArgs::ByteString(_) => {
            "Byte string literal pattern. It expands to a sequence of byte terminals.".to_string()
        }
        PatternArgs::Char(_) => {
            "Character literal pattern. It is available when `%tokentype` is `char`.".to_string()
        }
        PatternArgs::String(_) => {
            "String literal pattern. It expands to a sequence of character terminals.".to_string()
        }
        PatternArgs::Minus { .. } => {
            "`A - B` matches terminals in `A` excluding terminals in `B`.".to_string()
        }
        PatternArgs::Sep {
            at_least_one, lazy, trailing, ..
        } => {
            let quantifier = if *at_least_one {
                "one or more"
            } else {
                "zero or more"
            };
            let mode = if *lazy {
                "lazy / reduce-first"
            } else {
                "greedy / shift-first"
            };
            let ending = if trailing.is_some() {
                "A nonempty list may end with one separator. Its location includes that separator."
            } else {
                "A trailing separator is not allowed."
            };
            format!(
                "Matches {quantifier} `A` patterns separated by `Sep` ({mode}) and collects valued `A` matches into a `Vec`. {ending}"
            )
        }
    }
}

fn pattern_keyword_documentation(pattern: &PatternArgs) -> Option<String> {
    match pattern {
        PatternArgs::Ident(ident) if ident.value() == "error" => {
            completion::keyword_documentation("error")
        }
        PatternArgs::Sep { .. } => completion::keyword_documentation("$sep"),
        _ => None,
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct HoverRustType {
    name: String,
    boxed: bool,
}

pub(crate) fn pattern_final_type(grammar: &Types, pattern: &PatternArgs) -> String {
    hover_type_name(pattern_type(grammar, pattern).as_ref())
}

fn hover_type_line(ty: Option<&HoverRustType>) -> String {
    match ty {
        Some(ty) if ty.boxed => format!("Final type: `{}` (boxed)", ty.name),
        Some(ty) => format!("Final type: `{}`", ty.name),
        None => "Final type: `()`".to_string(),
    }
}

fn hover_type_name(ty: Option<&HoverRustType>) -> String {
    match ty {
        Some(ty) if ty.boxed => format!("{} (boxed)", ty.name),
        Some(ty) => ty.name.clone(),
        None => "()".to_string(),
    }
}

pub(crate) fn pattern_type(grammar: &Types, pattern: &PatternArgs) -> Option<HoverRustType> {
    match pattern {
        PatternArgs::Ident(ident) => {
            if ident.value() == "error" {
                return None;
            }
            if grammar.terminals.contains(ident.value()) {
                return Some(token_type(grammar));
            }
            let (ty, boxed) = grammar.nonterminal_type(ident.value())?;
            rust_type(ty, boxed)
        }
        PatternArgs::Plus { base, .. }
        | PatternArgs::Counted { base, .. }
        | PatternArgs::Star { base, .. } => {
            let base_type = pattern_type(grammar, base)?;
            Some(HoverRustType {
                name: format!("Vec<{}, A>", base_type.name),
                boxed: false,
            })
        }
        PatternArgs::Question { base, .. } => {
            let base_type = pattern_type(grammar, base)?;
            Some(HoverRustType {
                name: format!("Option<{}>", base_type.name),
                boxed: false,
            })
        }
        PatternArgs::Exclamation { .. } => None,
        PatternArgs::TerminalSet(_) | PatternArgs::Byte(_) | PatternArgs::Char(_) => {
            Some(token_type(grammar))
        }
        PatternArgs::ByteString(_) => Some(HoverRustType {
            name: "&'static [u8]".to_string(),
            boxed: false,
        }),
        PatternArgs::String(_) => Some(HoverRustType {
            name: "&'static str".to_string(),
            boxed: false,
        }),
        PatternArgs::Group { alternatives, .. } => group_type(grammar, alternatives),
        PatternArgs::Minus { .. } => Some(token_type(grammar)),
        PatternArgs::Sep { base, .. } => {
            let base_type = pattern_type(grammar, base)?;
            Some(HoverRustType {
                name: format!("Vec<{}, A>", base_type.name),
                boxed: false,
            })
        }
    }
}

fn group_type(grammar: &Types, alternatives: &[Vec<PatternArgs>]) -> Option<HoverRustType> {
    let mut alternatives = alternatives
        .iter()
        .map(|alternative| alternative_type(grammar, alternative));
    let first = alternatives.next()?;
    if alternatives.all(|ty| ty == first) {
        first
    } else {
        None
    }
}

fn alternative_type(grammar: &Types, alternative: &[PatternArgs]) -> Option<HoverRustType> {
    let child_types = alternative
        .iter()
        .filter_map(|pattern| pattern_type(grammar, pattern))
        .collect::<Vec<_>>();
    match child_types.len() {
        0 => None,
        1 => child_types.into_iter().next(),
        _ => Some(HoverRustType {
            name: format!(
                "({})",
                child_types
                    .iter()
                    .map(|ty| format!("{},", ty.name))
                    .collect::<Vec<_>>()
                    .join(" ")
            ),
            boxed: false,
        }),
    }
}

fn token_type(grammar: &Types) -> HoverRustType {
    rust_type(Some(&grammar.token), grammar.boxed).unwrap()
}

fn rust_type(ty: Option<&str>, boxed: bool) -> Option<HoverRustType> {
    let name = ty
        .map(|t| t.replace("__RustyLRAllocator", "A"))
        .filter(|ty| !ty.is_empty())?;
    Some(HoverRustType { name, boxed })
}
