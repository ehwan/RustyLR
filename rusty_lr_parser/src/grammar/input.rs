use proc_macro2::Ident;
use proc_macro2::TokenStream;
use quote::format_ident;
use quote::quote;
use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::hash::HashMap;
use rusty_lr_core::hash::HashSet;
use std::collections::BTreeMap;
use std::collections::BTreeSet;

use super::Grammar;
use super::ResolvedAllowTarget;
use super::ResolvedTableLayout;
use super::Terminal;
use super::TerminalClassDefinition;
use super::substitution::{Prefix, correction};
use crate::error::ArgError;
use crate::error::ParseArgError;
use crate::error::ParseError;
use crate::error::Warning;
use crate::nonterminal_info::NonTerminalInfo;
use crate::nonterminal_info::ReduceAction;
use crate::nonterminal_info::Rule;
use crate::parser::args::GrammarArgs;
use crate::parser::args::IdentOrLiteral;
use crate::parser::location::Located;
use crate::parser::location::Location;
use crate::parser::location::SpanManager;
use crate::parser::parser_expanded::GrammarContext;
use crate::pattern::Pattern;
use crate::pattern::PatternInternal;
use crate::pattern::PatternToToken;
use crate::rangeresolver::RangeResolver;
use crate::symbol::MappedSymbol;
use crate::terminal_info::TerminalInfo;
use crate::terminal_info::TerminalName;
use crate::utils;

/// One parse of a grammar, retained with its own input observations.
/// The CLI and macro may apply generation options before lowering it.
#[doc(hidden)]
pub struct ParsedGrammar {
    pub args: GrammarArgs,
    #[cfg(feature = "verification")]
    evidence: Option<super::grammar_input::GrammarInput>,
}

impl ParsedGrammar {
    pub fn parse(input: TokenStream, record: bool) -> Result<Self, (ParseArgError, SpanManager)> {
        #[cfg(feature = "verification")]
        if record {
            let mut evidence = super::grammar_input::GrammarInput::default();
            let args = Grammar::parse_observed(input, &mut evidence)?;
            evidence.recovered |= !args.error_recovered.is_empty();
            return Ok(Self {
                args,
                evidence: Some(evidence),
            });
        }
        #[cfg(not(feature = "verification"))]
        let _ = record;
        Ok(Self {
            args: Grammar::parse_args(input)?,
            #[cfg(feature = "verification")]
            evidence: None,
        })
    }

    pub fn lower(self) -> Result<Grammar, (ParseError, Option<Box<super::RenderedDiagnostic>>)> {
        let grammar = Grammar::from_grammar_args_with_diagnostics(self.args)?;
        #[cfg(feature = "verification")]
        let grammar = Grammar {
            grammar_input: self.evidence,
            ..grammar
        };
        Ok(grammar)
    }
}

impl Grammar {
    pub(crate) fn negate_terminal_set(
        &self,
        terminalset: &BTreeSet<Terminal>,
    ) -> BTreeSet<Terminal> {
        (0..self.terminals.len())
            .filter(|&i| !terminalset.contains(&i))
            .collect()
    }

    pub fn parse_args(input: TokenStream) -> Result<GrammarArgs, (ParseArgError, SpanManager)> {
        Self::parse_observed(input, &mut ())
    }

    fn parse_observed(
        input: TokenStream,
        observer: &mut impl crate::parser::lexer::Observe,
    ) -> Result<GrammarArgs, (ParseArgError, SpanManager)> {
        // The lexer owns the span table even if a fatal error consumes the parse stack.
        let mut spans = SpanManager::new();
        let mut context = GrammarContext::try_new()
            .map_err(|error| (ParseArgError::Allocation(error), SpanManager::new()))?;
        observer.initial(&context);
        let parsed =
            crate::parser::lexer::feed_recursive(observer, input, &mut context, &mut spans)
                .and_then(|()| context.accept());
        match parsed {
            Ok(mut args) => {
                args.span_manager = spans;
                Ok(*args)
            }
            Err(rusty_lr_core::parser::Failure::Allocation(error)) => {
                Err((ParseArgError::Allocation(error), SpanManager::new()))
            }
            Err(rusty_lr_core::parser::Failure::Syntax(error)) => {
                let message = error.to_string();
                let location = error.location.into();
                Err((ParseArgError::MacroLineParse { location, message }, spans))
            }
        }
    }

    pub fn arg_check_error(grammar_args: &GrammarArgs) -> Result<(), ArgError> {
        // %error
        if grammar_args.error_typename.len() > 1 {
            return Err(ArgError::MultipleErrorDefinition(
                grammar_args
                    .error_typename
                    .iter()
                    .map(|(loc, _)| loc)
                    .cloned()
                    .collect(),
            ));
        }

        // %location
        if grammar_args.location_typename.len() > 1 {
            return Err(ArgError::MultipleLocationDefinition(
                grammar_args
                    .location_typename
                    .iter()
                    .map(|(loc, _)| loc)
                    .cloned()
                    .collect(),
            ));
        }

        // %moduleprefix
        if grammar_args.module_prefix.len() > 1 {
            return Err(ArgError::MultipleModulePrefixDefinition(
                grammar_args
                    .module_prefix
                    .iter()
                    .map(|(loc, _)| loc)
                    .cloned()
                    .collect(),
            ));
        }

        // %tokentype
        if grammar_args.token_typename.is_empty() {
            return Err(ArgError::TokenTypeNotDefined);
        } else if grammar_args.token_typename.len() > 1 {
            return Err(ArgError::MultipleTokenTypeDefinition(
                grammar_args
                    .token_typename
                    .iter()
                    .map(|(loc, _)| loc)
                    .cloned()
                    .collect(),
            ));
        }

        // %start
        if grammar_args.start_rule_name.is_empty() {
            return Err(ArgError::StartNotDefined);
        }
        {
            let mut seen_starts = HashSet::default();
            for start_rule_name in &grammar_args.start_rule_name {
                let name = start_rule_name.value();
                if !seen_starts.insert(name.clone()) {
                    return Err(ArgError::DuplicateStartSymbol {
                        location: start_rule_name.location(),
                        name: name.clone(),
                    });
                }
            }
        }

        // Validate production modifiers before lowering patterns and actions.
        for rules in grammar_args.rules.iter() {
            for rule in rules.rule_lines.iter() {
                let precs: Vec<_> = rule.precs().collect();
                let dprecs: Vec<_> = rule.dprecs().collect();

                if precs.len() > 1 {
                    return Err(ArgError::MultiplePrecDefinition(
                        precs.into_iter().map(|prec| prec.location()).collect(),
                    ));
                }
                if dprecs.len() > 1 {
                    return Err(ArgError::MultipleDPrecDefinition(
                        dprecs.into_iter().map(|dprec| dprec.location()).collect(),
                    ));
                }
            }
        }

        // check duplicated names for terminals and non-terminals
        {
            let mut name_locations = BTreeMap::<String, Vec<Location>>::new();
            // collect locations in terminal definitions
            for (name, _) in grammar_args.terminals.iter() {
                name_locations
                    .entry(name.value().clone())
                    .or_default()
                    .push(name.location());
            }
            // collect locations in non-terminal definitions
            for rules in grammar_args.rules.iter() {
                name_locations
                    .entry(rules.name.value().clone())
                    .or_default()
                    .push(rules.name.location());
            }

            for (name, locations) in name_locations.into_iter() {
                if locations.len() > 1 {
                    return Err(ArgError::MultipleNameDefinition(name, locations));
                }
            }
        }

        // check reserved names for terminals and non-terminals
        {
            /// check if the given identifier name string is reserved
            fn is_reserved_name(name: &str) -> bool {
                if name == utils::AUGMENTED_NAME {
                    return true;
                }
                if name == utils::EOF_NAME {
                    return true;
                }
                if name == utils::ERROR_NAME {
                    return true;
                }
                false
            }

            let mut reserved_names = Vec::new();
            for (name, _) in grammar_args.terminals.iter() {
                if is_reserved_name(name) {
                    reserved_names.push(name.clone());
                }
            }
            for rules in grammar_args.rules.iter() {
                if is_reserved_name(&rules.name) {
                    reserved_names.push(rules.name.clone());
                }
            }

            if !reserved_names.is_empty() {
                return Err(ArgError::ReservedName(reserved_names));
            }
        }

        Ok(())
    }

    pub(crate) fn get_terminal_indices_from_char_range(
        &self,
        start: char,
        last: char,
    ) -> impl Iterator<Item = Terminal> + '_ {
        self.terminals
            .iter()
            .enumerate()
            .filter_map(move |(idx, terminal)| {
                if let TerminalName::CharRange(start_, last_) = &terminal.name {
                    if *last_ < start || *start_ > last {
                        None
                    } else {
                        Some(idx)
                    }
                } else {
                    None
                }
            })
    }
    pub(crate) fn get_terminal_index_from_char(&self, ch: char) -> Terminal {
        let name: TerminalName = (ch, ch).into();
        *self.terminals_index.get(&name).unwrap()
    }

    /// Build a grammar from parsed arguments.
    pub fn from_grammar_args(grammar_args: GrammarArgs) -> Result<Self, ParseError> {
        Self::from_grammar_args_with_diagnostics(grammar_args).map_err(|(error, _)| error)
    }

    /// Build a grammar and retain source labels for inference failures.
    /// Resolve the labels against the original argument span manager.
    pub fn from_grammar_args_with_diagnostics(
        grammar_args: GrammarArgs,
    ) -> Result<Self, (ParseError, Option<Box<super::RenderedDiagnostic>>)> {
        let mut diagnostic = None;
        Self::build_from_args(grammar_args, &mut diagnostic).map_err(|error| (error, diagnostic))
    }

    fn build_from_args(
        mut grammar_args: GrammarArgs,
        diagnostic: &mut Option<Box<super::RenderedDiagnostic>>,
    ) -> Result<Self, ParseError> {
        #[derive(Clone)]
        enum ResolveState {
            Unresolved,
            Resolving,
            Resolved(TokenStream),
        }

        struct ProviderInfo {
            #[allow(dead_code)]
            name: String,
            location: Location,
            stream: Option<TokenStream>,
            state: ResolveState,
        }

        const MAX_DEPTH: usize = 100;

        fn resolve_provider(
            name: &str,
            providers: &mut HashMap<String, ProviderInfo>,
            span_manager: &mut crate::parser::location::SpanManager,
            warnings: &mut Vec<Warning>,
            stack: &mut Vec<String>,
            depth: usize,
            ref_loc: Location,
        ) -> Result<TokenStream, ParseError> {
            if depth > MAX_DEPTH {
                return Err(ParseError::MaxSubstitutionDepthExceeded {
                    location: ref_loc,
                    max_depth: MAX_DEPTH,
                });
            }

            if stack.contains(&name.to_string()) {
                let mut path = stack.clone();
                path.push(name.to_string());
                return Err(ParseError::CircularDependency {
                    location: ref_loc,
                    path,
                });
            }

            if !providers.contains_key(name) {
                if name.starts_with("nonterm:") {
                    return Err(ParseError::NonTerminalNotDefined(ref_loc));
                } else if name.starts_with("term:") {
                    return Err(ParseError::TerminalNotDefined(ref_loc));
                } else {
                    return Err(ParseError::TerminalNotDefined(ref_loc));
                }
            }

            let state = providers.get(name).unwrap().state.clone();
            match state {
                ResolveState::Resolved(resolved_stream) => {
                    return Ok(resolved_stream);
                }
                ResolveState::Resolving => {
                    let mut path = stack.clone();
                    path.push(name.to_string());
                    return Err(ParseError::CircularDependency {
                        location: ref_loc,
                        path,
                    });
                }
                ResolveState::Unresolved => {}
            }

            providers.get_mut(name).unwrap().state = ResolveState::Resolving;
            stack.push(name.to_string());

            let raw_stream = providers.get(name).unwrap().stream.clone();
            let resolved_stream = match raw_stream {
                Some(stream) => substitute_stream(
                    stream,
                    providers,
                    span_manager,
                    warnings,
                    stack,
                    depth + 1,
                    true,
                )?,
                None => {
                    debug_assert!(name.starts_with("nonterm:"));
                    quote! { () }
                }
            };

            stack.pop();
            providers.get_mut(name).unwrap().state =
                ResolveState::Resolved(resolved_stream.clone());

            Ok(resolved_stream)
        }

        fn substitute_stream(
            stream: TokenStream,
            providers: &mut HashMap<String, ProviderInfo>,
            span_manager: &mut crate::parser::location::SpanManager,
            warnings: &mut Vec<Warning>,
            stack: &mut Vec<String>,
            depth: usize,
            lint: bool,
        ) -> Result<TokenStream, ParseError> {
            let mut result = TokenStream::new();
            let mut iter = stream.into_iter().peekable();

            let mut prefix = Prefix::default();
            while let Some(tt) = iter.next() {
                let previous = prefix.advance(&tt);
                match tt {
                    proc_macro2::TokenTree::Punct(punct) if punct.as_char() == '$' => {
                        // Rust fragment tokens may be nested inside a single grammar span.
                        let idx = span_manager.add_span(punct.span());
                        let ref_loc = Location::Range(idx, idx + 1);

                        if let Some(proc_macro2::TokenTree::Ident(ident)) = iter.peek() {
                            let ident_name = ident.to_string();
                            let key = match ident_name.as_str() {
                                "error" => Some("errortype".to_owned()),
                                "tokentype" | "location" | "allocator" | "errortype"
                                | "moduleprefix" => Some(ident_name.clone()),
                                _ => ["term", "nonterm"]
                                    .into_iter()
                                    .map(|kind| format!("{kind}:{ident_name}"))
                                    .find(|key| providers.contains_key(key)),
                            };
                            if let Some(key) = key {
                                // The same provider may be valid in a semantic value.
                                // Report the directive that requires a fixed token type.
                                if key == "allocator"
                                    && stack.first().is_some_and(|root| root == "tokentype")
                                {
                                    return Err(ParseError::AllocatorInTokenType(
                                        providers["tokentype"].location,
                                    ));
                                }
                                iter.next();
                                prefix = Prefix::Ordinary;
                                result.extend(resolve_provider(
                                    &key,
                                    providers,
                                    span_manager,
                                    warnings,
                                    stack,
                                    depth,
                                    ref_loc,
                                )?);
                                continue;
                            }
                            // Leave all unknown names untouched, even when suggesting a correction.
                            if lint
                                && !matches!(previous, Prefix::Location)
                                && let Some(candidate) =
                                    correction(&ident_name, providers.keys(), stack)
                            {
                                span_manager.add_span(ident.span());
                                warnings.push(Warning::SubstitutionTypo {
                                    name: Located::new(ident_name, Location::Range(idx, idx + 2)),
                                    candidate: candidate.to_owned(),
                                });
                            }
                        }

                        result.extend(std::iter::once(proc_macro2::TokenTree::Punct(punct)));
                    }
                    proc_macro2::TokenTree::Group(group) => {
                        let substituted_stream = substitute_stream(
                            group.stream(),
                            providers,
                            span_manager,
                            warnings,
                            stack,
                            depth,
                            lint && !matches!(previous, Prefix::Bang | Prefix::OpaqueGroup),
                        )?;
                        let mut new_group =
                            proc_macro2::Group::new(group.delimiter(), substituted_stream);
                        new_group.set_span(group.span());
                        result.extend(std::iter::once(proc_macro2::TokenTree::Group(new_group)));
                    }
                    other => {
                        result.extend(std::iter::once(other));
                    }
                }
            }

            Ok(result)
        }

        // Initialize providers
        let mut providers: HashMap<String, ProviderInfo> = HashMap::default();

        let moduleprefix_loc = grammar_args
            .module_prefix
            .first()
            .map(|(l, _)| *l)
            .unwrap_or(Location::CallSite);
        let moduleprefix_stream = grammar_args
            .module_prefix
            .first()
            .map(|(_, s)| s.clone())
            .unwrap_or(quote! { ::rusty_lr });
        providers.insert(
            "moduleprefix".to_string(),
            ProviderInfo {
                name: "moduleprefix".to_string(),
                location: moduleprefix_loc,
                stream: Some(moduleprefix_stream),
                state: ResolveState::Unresolved,
            },
        );

        // The generated context binds this parameter at construction.
        providers.insert(
            "allocator".into(),
            ProviderInfo {
                name: "allocator".into(),
                location: Location::CallSite,
                stream: Some(quote! {__RustyLRAllocator}),
                state: ResolveState::Unresolved,
            },
        );

        let errortype_loc = grammar_args
            .error_typename
            .first()
            .map(|(l, _)| *l)
            .unwrap_or(Location::CallSite);
        let errortype_stream = grammar_args
            .error_typename
            .first()
            .map(|(_, s)| s.clone())
            .unwrap_or(quote! { $moduleprefix::DefaultReduceActionError });
        providers.insert(
            "errortype".to_string(),
            ProviderInfo {
                name: "errortype".to_string(),
                location: errortype_loc,
                stream: Some(errortype_stream),
                state: ResolveState::Unresolved,
            },
        );

        if let Some((loc, stream)) = grammar_args.token_typename.first() {
            providers.insert(
                "tokentype".to_string(),
                ProviderInfo {
                    name: "tokentype".to_string(),
                    location: *loc,
                    stream: Some(stream.clone()),
                    state: ResolveState::Unresolved,
                },
            );
        }

        let explicit_location = !grammar_args.location_typename.is_empty();
        // A runtime facade can re-export a different DefaultLocation.
        let builtin_location = !explicit_location && grammar_args.module_prefix.is_empty();
        let location_loc = grammar_args
            .location_typename
            .first()
            .map(|(l, _)| *l)
            .unwrap_or(Location::CallSite);
        let location_stream = grammar_args
            .location_typename
            .first()
            .map(|(_, s)| s.clone())
            .unwrap_or(quote! { $moduleprefix::DefaultLocation });
        providers.insert(
            "location".to_string(),
            ProviderInfo {
                name: "location".to_string(),
                location: location_loc,
                stream: Some(location_stream),
                state: ResolveState::Unresolved,
            },
        );

        for (ident, stream) in &grammar_args.terminals {
            providers.insert(
                format!("term:{}", ident.value()),
                ProviderInfo {
                    name: format!("term:{}", ident.value()),
                    location: ident.location(),
                    stream: Some(stream.clone()),
                    state: ResolveState::Unresolved,
                },
            );
        }

        // Retain the original type span, never a Vec introduced by a
        // substitution. User nonterminals are inserted in declaration order.
        let mut list_declarations = Vec::new();
        for (index, rules_arg) in grammar_args.rules.iter().enumerate() {
            if let Some(ty) = &rules_arg.typename
                && let Some(declaration) = super::type_inference::plain_vec(ty)
            {
                list_declarations.push((index, declaration));
            }
            let stream = if is_placeholder_type(&rules_arg.typename) {
                let placeholder_name =
                    format_ident!("__rustylr_placeholder_{}", rules_arg.name.value());
                Some(quote! { #placeholder_name })
            } else {
                rules_arg.typename.clone()
            };

            providers.insert(
                format!("nonterm:{}", rules_arg.name.value()),
                ProviderInfo {
                    name: format!("nonterm:{}", rules_arg.name.value()),
                    location: rules_arg.name.location(),
                    stream,
                    state: ResolveState::Unresolved,
                },
            );
        }

        // Resolve the token type first so transitive uses of $allocator are
        // visible before any of its dependencies have been cached.
        let mut provider_keys: Vec<String> = providers.keys().cloned().collect();
        provider_keys.sort_unstable_by_key(|key| key != "tokentype");
        let mut warnings = grammar_args.warnings;
        let mut stack = Vec::new();
        for key in provider_keys {
            let loc = providers[&key].location;
            resolve_provider(
                &key,
                &mut providers,
                &mut grammar_args.span_manager,
                &mut warnings,
                &mut stack,
                0,
                loc,
            )?;
        }

        // Write resolved streams back
        if let Some(entry) = providers.get("moduleprefix") {
            if let ResolveState::Resolved(resolved) = &entry.state {
                if let Some(first) = grammar_args.module_prefix.first_mut() {
                    first.1 = resolved.clone();
                } else {
                    grammar_args
                        .module_prefix
                        .push((Location::CallSite, resolved.clone()));
                }
            }
        }

        if let Some(entry) = providers.get("errortype") {
            if let ResolveState::Resolved(resolved) = &entry.state {
                if let Some(first) = grammar_args.error_typename.first_mut() {
                    first.1 = resolved.clone();
                } else {
                    grammar_args
                        .error_typename
                        .push((Location::CallSite, resolved.clone()));
                }
            }
        }

        if let Some(entry) = providers.get("tokentype") {
            if let ResolveState::Resolved(resolved) = &entry.state {
                if let Some(first) = grammar_args.token_typename.first_mut() {
                    first.1 = resolved.clone();
                }
            }
        }

        if let Some(entry) = providers.get("location") {
            if let ResolveState::Resolved(resolved) = &entry.state {
                if let Some(first) = grammar_args.location_typename.first_mut() {
                    first.1 = resolved.clone();
                } else {
                    grammar_args
                        .location_typename
                        .push((Location::CallSite, resolved.clone()));
                }
            }
        }

        for (ident, stream) in &mut grammar_args.terminals {
            if let Some(entry) = providers.get(&format!("term:{}", ident.value())) {
                if let ResolveState::Resolved(resolved) = &entry.state {
                    *stream = resolved.clone();
                }
            }
        }

        for rules_arg in &mut grammar_args.rules {
            if rules_arg.typename.is_some() {
                if let Some(entry) = providers.get(&format!("nonterm:{}", rules_arg.name.value())) {
                    if let ResolveState::Resolved(resolved) = &entry.state {
                        if !is_placeholder_type(&rules_arg.typename) {
                            rules_arg.typename = Some(resolved.clone());
                        }
                    }
                }
            }
        }

        for rules_arg in &mut grammar_args.rules {
            for rule_line in &mut rules_arg.rule_lines {
                if let Some(action_stream) = &mut rule_line.reduce_action {
                    *action_stream = substitute_stream(
                        action_stream.clone(),
                        &mut providers,
                        &mut grammar_args.span_manager,
                        &mut warnings,
                        &mut stack,
                        0,
                        true,
                    )?;
                }
            }
        }

        let module_prefix = grammar_args.module_prefix.into_iter().next().unwrap().1;
        let error_typename = grammar_args.error_typename.into_iter().next().unwrap().1;
        let location_typename = grammar_args.location_typename.into_iter().next().unwrap().1;

        let (is_tokentype_boxed, token_typename) = {
            let stream = grammar_args.token_typename.into_iter().next().unwrap().1;
            let (boxed, stripped) = check_and_strip_box(stream);
            (boxed, stripped)
        };

        let mut grammar = Grammar {
            module_prefix,
            token_typename,
            is_tokentype_boxed,
            merges: Default::default(),

            error_typename,
            start_rule_names: grammar_args.start_rule_name.clone(),

            terminals: Default::default(),
            terminals_index: Default::default(),
            precedence_types: Default::default(),
            precedence_levels: Default::default(),

            nonterminals: Default::default(),
            #[cfg(feature = "playground-bindings")]
            track_bindings: false,
            #[cfg(feature = "playground-bindings")]
            analysis_indices: Vec::new(),
            #[cfg(feature = "playground-bindings")]
            syntax_edges: Default::default(),
            nonterminals_index: Default::default(),

            deny_conflicts: grammar_args.deny_conflicts,
            deny_ambiguity: grammar_args.deny_ambiguity,

            is_char: false,
            is_u8: false,
            optimization: grammar_args.optimization,
            optimize: grammar_args.optimization != crate::Optimization::None,

            builder: rusty_lr_core::builder::Grammar::new(),
            states: Vec::new(),
            lookahead_savings: 0,
            lookahead_guards: Default::default(),
            class_continuations: None,
            shift_block: None,
            #[cfg(feature = "verification")]
            state_certificates: Vec::new(),
            #[cfg(feature = "verification")]
            evidence: Default::default(),
            #[cfg(feature = "verification")]
            grammar_input: None,
            #[cfg(feature = "verification")]
            // Generator unit tests exercise the intermediate checks as well as
            // complete emissions. Library callers always opt in per grammar.
            verifier: if cfg!(all(test, feature = "verification-tests")) {
                Some(super::verification::find_verifier().expect("generator tests need rustylr-verify"))
            } else {
                None
            },
            analysis_state: None,
            can_inspect_states: false,

            terminal_class_id: Vec::new(),
            terminal_classes: Vec::new(),
            other_terminal_class_id: 0,
            other_used: false,
            error_used: false,
            builtin_location,
            custom_location: explicit_location && !is_integer_range(&location_typename),
            glr_foldable: Default::default(),
            repetition_barriers: Default::default(),

            other_terminal_index: 0,
            range_resolver: RangeResolver::new(),

            resolved_layout: ResolvedTableLayout::SparseFlat,
            layout: grammar_args.layout,
            dense_limit: grammar_args.dense_limit,

            location_typename,
            error_precedence: None,
            custom_reduce_actions: Vec::new(),
            action_checks: Vec::new(),

            span_manager: grammar_args.span_manager,

            warnings,
            infos: Vec::new(),
            allowed_diagnostics: HashMap::default(),
            precedence_sources: Default::default(),
            conflict_exceptions: Vec::new(),
        };
        grammar.is_char = grammar.token_typename.to_string() == "char";
        grammar.is_u8 = grammar.token_typename.to_string() == "u8";

        // add char ranges to resolver
        // iterate over all rules, reduce_type or precedence definitions,
        // checks for what *character ranges* like [a-z] were used.
        // We need to support the whole unicode range (1 ~ 0x10FFFF),
        // but we can't assign every single character to a self.terminals.
        // Rather, we assign a range of characters to a single self.terminals
        if grammar.is_char || grammar.is_u8 {
            // resolve allowed diagnostics ranges first
            for (_, opt_target) in &grammar_args.allowed_diagnostics {
                if let Some(target) = opt_target {
                    target.range_resolve(&mut grammar)?;
                }
            }

            // add terminals from %prec definition in each rule
            for rules_arg in grammar_args.rules.iter() {
                for rule in rules_arg.rule_lines.iter() {
                    if let Some(prec_ident) = rule.precs().next() {
                        prec_ident.range_resolve(&mut grammar)?;
                    }
                }
            }

            // precedence orders
            for (_, _, orders) in grammar_args.precedences.iter() {
                for item in orders {
                    item.range_resolve(&mut grammar)?;
                }
            }

            // production rule definition
            for rules_arg in grammar_args.rules.iter() {
                for rule in &rules_arg.rule_lines {
                    if let Some(prec_ident) = rule.precs().next() {
                        prec_ident.range_resolve(&mut grammar)?;
                    }
                    for (_, pattern) in &rule.tokens {
                        pattern.range_resolve(&mut grammar)?;
                    }
                }
            }

            // add TerminalInfo based on ranges
            for (start, last) in grammar.range_resolver.scalar_ranges() {
                let name = TerminalName::CharRange(start, last);
                let terminal_info = TerminalInfo {
                    name: name.clone(),
                    precedence: None,
                    body: quote! { range_term },
                };
                let index = grammar.terminals.len();
                grammar.terminals.push(terminal_info);
                grammar.terminals_index.insert(name, index);
            }
            if !grammar_args.terminals.is_empty() {
                return Err(ParseError::TokenInLiteralMode(
                    grammar_args
                        .terminals
                        .iter()
                        .map(|(name, _)| name.location())
                        .collect(),
                ));
            }
        } else {
            // add %token terminals
            for (index, (ident, token_expr)) in grammar_args.terminals.into_iter().enumerate() {
                let name = TerminalName::Ident(ident.value().clone());

                let terminal_info = TerminalInfo {
                    name: name.clone(),
                    precedence: None,
                    body: token_expr,
                };
                grammar.terminals.push(terminal_info);
                grammar.terminals_index.insert(name, index);
            }
        }

        // add other_terminals
        {
            let name = TerminalName::Ident(utils::OTHERS_TERMINAL_NAME.to_string());

            let terminal_info = TerminalInfo {
                name: name.clone(),
                precedence: None,
                body: TokenStream::new(),
            };
            let idx = grammar.terminals.len();
            grammar.other_terminal_index = idx;
            grammar.terminals.push(terminal_info);
            grammar.terminals_index.insert(name, idx);
        }

        // insert rule typenames first, since it will be used when inserting rule definitions below
        for (rule_idx, rules_arg) in grammar_args.rules.iter().enumerate() {
            let is_boxed = if let Some(rt) = &rules_arg.typename {
                let (boxed, _) = check_and_strip_box(rt.clone());
                boxed
            } else {
                false
            };

            let ruletype = if rules_arg.typename.is_none() {
                None
            } else if is_placeholder_type(&rules_arg.typename) {
                let placeholder_name =
                    format_ident!("__rustylr_placeholder_{}", rules_arg.name.value());
                Some(quote! { #placeholder_name })
            } else {
                let (_, stripped) = check_and_strip_box(rules_arg.typename.clone().unwrap());
                Some(stripped)
            };

            let nonterminal = NonTerminalInfo {
                name: rules_arg.name.clone(),
                pretty_name: rules_arg.name.value().clone(),
                ruletype,
                ruletype_boxed: is_boxed,
                rules: Vec::new(), // production rules will be added later
                root_location: None,
                protected: false,
                nonterm_type: None,
            };

            grammar.nonterminals.push(nonterminal);

            grammar
                .nonterminals_index
                .insert(rules_arg.name.value().clone(), rule_idx);
        }

        for (target, action) in grammar_args.merges {
            let name = target.value();
            let invalid = |message| ParseError::InvalidMerge {
                location: target.location(),
                message,
            };
            let Some(&id) = grammar.nonterminals_index.get(name) else {
                return Err(invalid(format!(
                    "%merge requires a defined nonterminal, found `{name}`"
                )));
            };
            if grammar.merges.contains_key(name) {
                return Err(invalid(format!("duplicate %merge for `{name}`")));
            }
            let nt = &mut grammar.nonterminals[id];
            if action.is_none() && nt.ruletype.is_some() {
                return Err(invalid(format!(
                    "%merge {name} requires an action to combine values"
                )));
            }
            let action = substitute_stream(
                action.unwrap_or_default(),
                &mut providers,
                &mut grammar.span_manager,
                &mut grammar.warnings,
                &mut stack,
                0,
                true,
            )?;
            let action = rename_tokenstream_recursive(action, None, &mut grammar.span_manager, None)
                .map_err(|error| match error {
                    ParseError::BisonVariableOutOfRange { .. } | ParseError::BisonVariableZero(_) =>
                        invalid(format!("%merge {name} has no production positions. Use the merge bindings or @$ for the shared location")),
                    other => other,
                })?;
            nt.protected = true;
            grammar.merges.insert(
                name.clone(),
                super::Merge {
                    location: target.location(),
                    action,
                    local_only: false,
                },
            );
        }

        // precedence orders
        let mut reduce_definitions: HashMap<
            IdentOrLiteral,
            Located<rusty_lr_core::production::Associativity>,
        > = HashMap::default();

        for (level, (location, reduce_type, items)) in
            grammar_args.precedences.into_iter().enumerate()
        {
            grammar
                .precedence_types
                .push(Located::new(reduce_type, location)); // set i'th level's precedence type
            for item in items {
                let item_location = item.location();
                let item_prec = Located::new(level, item_location);
                match &item {
                    IdentOrLiteral::Ident(ident) => {
                        if let Some(&term_idx) = grammar
                            .terminals_index
                            .get(&TerminalName::Ident(ident.value().clone()))
                        // TODO do not clone ident.value() here, use &str instead
                        {
                            grammar.terminals[term_idx].precedence = Some(item_prec);
                        } else if ident.value().as_str() == utils::ERROR_NAME {
                            grammar.error_precedence = Some(level);
                        }
                    }
                    IdentOrLiteral::Byte(b) => {
                        let ch = *b.value();
                        if let Some(&term_idx) = grammar.terminals_index.get(&(ch, ch).into()) {
                            grammar.terminals[term_idx].precedence = Some(item_prec);
                        } else {
                            unreachable!("unexpected char type in precedence order");
                        }
                    }
                    IdentOrLiteral::Char(ch) => {
                        let ch = *ch.value();
                        if let Some(&term_idx) = grammar.terminals_index.get(&(ch, ch).into()) {
                            grammar.terminals[term_idx].precedence = Some(item_prec);
                        } else {
                            unreachable!("unexpected char type in precedence order");
                        }
                    }
                }
                if let Some(rt) = reduce_type {
                    if let Some(old) = reduce_definitions.get(&item) {
                        if *old.value() != rt {
                            return Err(ParseError::MultipleReduceDefinition(vec![
                                *old,
                                Located::new(rt, location),
                            ]));
                        }
                    } else {
                        reduce_definitions.insert(item.clone(), Located::new(rt, location));
                    }
                }
                if let Some(old) = grammar.precedence_levels.insert(item, item_prec) {
                    return Err(ParseError::MultiplePrecedenceOrderDefinition(vec![
                        item_location,
                        old.location(),
                    ]));
                }
            }
        }

        // pattern map for auto-generated rules
        let mut pattern_map: HashMap<Pattern, PatternToToken> = HashMap::default();
        let mut list_checks = Vec::new();
        let mut value_checks = Vec::new();
        let mut reads = Vec::new();

        // insert production rules & auto-generated rules from regex pattern
        for (rule_idx, rules) in grammar_args.rules.into_iter().enumerate() {
            let mut rule_lines = Vec::new();
            let mut checks = crate::parser::args::PatternChecks {
                owner: Some(&rules.name),
                ..Default::default()
            };
            // Leading and trailing empty alternatives are conventional. Check
            // only a bare alternative bounded by two actual '|' separators.
            for pair in rules.rule_lines.windows(2).skip(1) {
                let empty = &pair[0];
                if empty.tokens.is_empty()
                    && empty.reduce_action.is_none()
                    && empty.precs.is_empty()
                {
                    grammar.warnings.push(Warning::EmptyAlternative {
                        nonterm_name: rules.name.clone(),
                        location: empty.separator_location.merge(&pair[1].separator_location),
                    });
                }
            }
            for mut rule in rules.rule_lines.into_iter() {
                // The grammar formerly accepted a single integer block here as
                // a reduce action. Only the final, unmodified suffix has both readings.
                let ambiguous_count = if rule.reduce_action.is_none()
                    && rule.precs.is_empty()
                    && let Some((
                        _,
                        crate::parser::args::PatternArgs::Counted {
                            bounds,
                            lazy: false,
                            op_location,
                            ..
                        },
                    )) = rule.tokens.last()
                    && bounds.exact
                {
                    grammar
                        .warnings
                        .push(crate::error::Warning::AmbiguousRepetition {
                            nonterm_name: rules.name.clone(),
                            count: bounds.min,
                            location: *op_location,
                        });
                    Some(bounds.min)
                } else {
                    None
                };
                // Only source bindings count. Lowering adds implicit symbol names
                // and later renames shadowed bindings for positional access.
                let mut bindings = HashMap::default();
                for binding in rule.tokens.iter().filter_map(|(name, _)| name.as_ref()) {
                    // Raw and ordinary spellings share a Rust identifier
                    // and a generated location name. Preserve both spellings in the rule.
                    let name = utils::ident_fragment(binding.value());
                    if name != "_"
                        && let Some(previous) = bindings.insert(name, binding.location())
                    {
                        grammar.warnings.push(Warning::BindingShadow {
                            nonterm_name: rules.name.clone(),
                            binding: binding.clone(),
                            previous,
                        });
                    }
                }
                let mut tokens = Vec::with_capacity(rule.tokens.len());
                let mut patterns = Vec::with_capacity(rule.tokens.len());
                let explicit: Vec<_> = rule.tokens.iter().map(|(name, _)| name.is_some()).collect();
                for (mapto, pattern) in std::mem::take(&mut rule.tokens) {
                    let location = pattern.location();
                    let pattern = pattern.lower(&mut grammar, false, &mut checks)?;
                    let pattern_rule =
                        pattern.to_token(&mut grammar, &mut pattern_map, location.clone())?;
                    for (loc, item) in checks.list_items.drain(..) {
                        if let Symbol::NonTerminal(n) = pattern_map[&item].symbol {
                            list_checks.push((rule_idx, loc, n));
                        }
                    }

                    tokens.push(MappedSymbol {
                        symbol: pattern_rule.symbol,
                        mapto: mapto.or_else(|| pattern_rule.mapto.clone()),
                        location,
                        reduce_action_chains: Vec::new(),
                    });
                    patterns.push(pattern_rule);
                }

                let prec = grammar.production_precedence(
                    &tokens,
                    rule.precs().next(),
                    rule.separator_location,
                )?;
                // parse %dprec literal value
                let dprec = match rule.dprecs().next() {
                    Some(dprec) => {
                        let val = match dprec.base10_parse::<usize>() {
                            Ok(val) => val,
                            Err(_) => {
                                return Err(ParseError::OnlyUsizeLiteral(dprec.location()));
                            }
                        };
                        Some(Located::new(val, dprec.location()))
                    }
                    _ => None,
                };

                // rename all '@var_name' to '__rustylr_location_{var_name}'
                // if reduce_action is not defined, check if it can be auto-generated
                let reduce_action = if let Some(reduce_action) = rule.reduce_action.take() {
                    let body = unescape_numeric_action(reduce_action);
                    let new_reduce_action = rename_tokenstream_recursive(
                        body,
                        Some(tokens.len()),
                        &mut grammar.span_manager,
                        Some(&mut reads),
                    )?;
                    // Resolve the result type only after all forward references
                    // and inferred declarations are known.
                    for read in reads.drain(..) {
                        if let Symbol::NonTerminal(target) = tokens[read.position - 1].symbol
                            && !grammar.nonterminals[target].is_auto_generated()
                        {
                            value_checks.push((rule_idx, target, read));
                        }
                    }

                    // check if this reduce action can be identity action; i.e., { $1 }
                    fn tokenstream_contains_unique_ident(ts: TokenStream) -> Option<Ident> {
                        let mut it = ts.into_iter();
                        match it.next() {
                            Some(proc_macro2::TokenTree::Ident(ident)) => {
                                if it.next().is_none() {
                                    Some(ident)
                                } else {
                                    None
                                }
                            }
                            Some(proc_macro2::TokenTree::Group(group)) => {
                                if group.delimiter() != proc_macro2::Delimiter::Brace {
                                    return None;
                                }
                                if it.next().is_some() {
                                    return None;
                                }
                                tokenstream_contains_unique_ident(group.stream())
                            }
                            _ => None,
                        }
                    }
                    let identity = if let Some(unique_ident) =
                        tokenstream_contains_unique_ident(new_reduce_action.clone())
                    {
                        if let Some(idx) = {
                            let s = unique_ident.to_string();
                            if s.starts_with("__rustylr_data_") {
                                s["__rustylr_data_".len()..].parse::<usize>().ok()
                            } else {
                                None
                            }
                        } {
                            if idx < tokens.len() { Some(idx) } else { None }
                        } else {
                            let ident = unique_ident.to_string();
                            tokens
                                .iter()
                                .enumerate()
                                .rev()
                                .find(|(_, token)| {
                                    token.mapto.as_ref().is_some_and(|m| {
                                        utils::ident_fragment(m.value())
                                            == utils::ident_fragment(&ident)
                                    })
                                })
                                .map(|(idx, _)| idx)
                        }
                    } else {
                        None
                    };
                    let action = identity
                        .map(ReduceAction::Identity)
                        .unwrap_or_else(|| ReduceAction::new_custom(new_reduce_action.clone()));
                    grammar.warn_action_bindings(
                        &rules.name,
                        &tokens,
                        &explicit,
                        rule.precs().next(),
                        &action,
                        &new_reduce_action,
                    );
                    Some(action)
                } else if rules.typename.is_some() {
                    // Use pattern types before lowering loses the distinction
                    // between a discarded value and its underlying symbol.
                    let mut values = patterns
                        .iter()
                        .enumerate()
                        .filter_map(|(i, p)| p.ruletype.as_ref().map(|_| i));
                    match (values.next(), values.next()) {
                        (Some(i), None) => Some(ReduceAction::Identity(i)),
                        (Some(i), Some(j)) if is_placeholder_type(&rules.typename) => Some(
                            ReduceAction::Tuple([i, j].into_iter().chain(values).collect()),
                        ),
                        _ => {
                            let loc = if tokens.is_empty() {
                                rule.separator_location.clone()
                            } else {
                                let first = rule.separator_location.clone();
                                let last = &tokens.last().unwrap().location;
                                first.merge(last)
                            };

                            return Err(ParseError::RuleTypeDefinedButActionNotDefined {
                                nonterm: rules.name.location(),
                                rule: loc,
                                ambiguous_count,
                            });
                        }
                    }
                } else {
                    None
                };

                if let Some(ReduceAction::Identity(idx)) = &reduce_action {
                    if tokens[*idx].mapto.is_none() {
                        tokens[*idx].mapto = Some(Located::new(
                            format!("__rustylr_token{}", idx),
                            Location::CallSite,
                        ));
                    }
                }

                // check for duplicated token.mapto
                // if there are variable with same name, the last one will be used (by shadowing)
                // so set the front one to `None`
                for right_token in 0..tokens.len() {
                    if let Some(right_mapto) = tokens[right_token].mapto.as_ref().cloned() {
                        for left_token in 0..right_token {
                            if tokens[left_token].mapto.as_ref().is_some_and(|m| {
                                utils::ident_fragment(m.value())
                                    == utils::ident_fragment(right_mapto.value())
                            }) {
                                tokens[left_token].mapto = Some(Located::new(
                                    format!("__rustylr_token{}", left_token),
                                    Location::CallSite,
                                ));
                            }
                        }
                    }
                }

                rule_lines.push(Rule {
                    tokens,
                    reduce_action,
                    separator_location: rule.separator_location,
                    prec,
                    dprec,
                    shift_reduce_order: None,
                    #[cfg(feature = "playground-bindings")]
                    syntax: Default::default(),
                    is_used: true,
                });
            }

            // production rules set here
            grammar.nonterminals[rule_idx].rules = rule_lines;
        }
        // Forward references are now known. A nullable item would permit a
        // lone separator, and a nullable separator would duplicate every
        // nonempty result. Trailing lists already reject both cases.
        let mut nullable = None;
        let mut trailing_lists = pattern_map
            .iter()
            .filter_map(|(pattern, token)| {
                let PatternInternal::Sep {
                    base,
                    delimiter,
                    trailing: true,
                    ..
                } = &pattern.internal
                else {
                    return None;
                };
                let Symbol::NonTerminal(index) = token.symbol else {
                    unreachable!()
                };
                Some((index, base, delimiter))
            })
            .collect::<Vec<_>>();
        trailing_lists.sort_unstable_by_key(|&(index, ..)| index);
        for (index, base, delimiter) in trailing_lists {
            for (operand, kind) in [(base, "item"), (delimiter, "separator")] {
                if let Symbol::NonTerminal(n) = pattern_map[operand.as_ref()].symbol
                    && nullable.get_or_insert_with(|| grammar.derivable(false))[n]
                {
                    return Err(ParseError::NullableSepOperand {
                        location: grammar.nonterminals[index].name.location(),
                        kind,
                    });
                }
            }
        }
        for (owner, location, item) in list_checks {
            if nullable.get_or_insert_with(|| grammar.derivable(false))[item] {
                grammar.warnings.push(Warning::NullableListItem {
                    nonterm_name: grammar.nonterminals[owner].name.clone(),
                    location,
                });
            }
        }
        if let Err(report) = grammar.resolve_placeholder_types() {
            let location = report.labels[0].location;
            *diagnostic = Some(report);
            return Err(ParseError::TypeInferenceFailed(location));
        }

        for (owner, target, read) in value_checks {
            if grammar.nonterminals[target].ruletype.is_none() {
                let start = grammar.span_manager.add_span(read.dollar);
                grammar.span_manager.add_span(read.number);
                grammar.warnings.push(Warning::ValuelessReference {
                    nonterm_name: grammar.nonterminals[owner].name.clone(),
                    symbol: grammar.nonterminals[target].name.clone(),
                    position: read.position,
                    location: Location::Range(start, start + 2),
                });
            }
        }
        grammar.warn_list_allocators(list_declarations, &pattern_map);
        grammar.record_action_checks();
        drop(pattern_map);

        // check start rules are valid
        for start_rule_name in &grammar.start_rule_names {
            let name = start_rule_name.value();
            if !grammar.nonterminals_index.contains_key(name) {
                return Err(ParseError::StartNonTerminalNotDefined(
                    start_rule_name.location(),
                ));
            }
        }

        // insert augmented rule
        {
            let augmented_name =
                Located::new(utils::AUGMENTED_NAME.to_string(), Location::CallSite);
            let mut augmented_rules = Vec::new();

            for (i, start_rule_name) in grammar.start_rule_names.iter().enumerate() {
                let start_idx = grammar
                    .nonterminals_index
                    .get(start_rule_name.value())
                    .unwrap();
                let rule = Rule {
                    tokens: vec![
                        MappedSymbol {
                            symbol: Symbol::Terminal(TerminalSymbol::VirtualStart(i as u32)),
                            mapto: None,
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        },
                        MappedSymbol {
                            symbol: Symbol::NonTerminal(*start_idx),
                            mapto: None,
                            location: Location::CallSite,
                            reduce_action_chains: Vec::new(),
                        },
                        MappedSymbol {
                            symbol: Symbol::Terminal(TerminalSymbol::Eof),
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
                augmented_rules.push(rule);
                grammar.nonterminals[*start_idx].protected = true;
            }

            let nonterminal_info = NonTerminalInfo {
                name: augmented_name.clone(),
                pretty_name: utils::AUGMENTED_NAME.to_string(),
                ruletype: None,
                ruletype_boxed: false,
                root_location: None,
                rules: augmented_rules,
                protected: true,
                nonterm_type: Some(rusty_lr_core::parser::nonterminal::NonTerminalType::Augmented),
            };

            let augmented_idx = grammar.nonterminals.len();
            grammar.nonterminals.push(nonterminal_info);
            grammar
                .nonterminals_index
                .insert(augmented_name.into_value(), augmented_idx);
        }

        // initialize terminal classes with one-terminal-one-class
        grammar.terminal_class_id.reserve(grammar.terminals.len());
        grammar.terminal_classes.reserve(grammar.terminals.len());
        let mut multiterm_counter = 0;
        for i in 0..grammar.terminals.len() {
            let len = grammar.terminals[i].name.count();
            if len > 1 {
                multiterm_counter += 1;
            }
            grammar.terminal_class_id.push(i);

            let mut ranges = Vec::new();
            if grammar.is_char || grammar.is_u8 {
                // check if this terminal is a range
                if let TerminalName::CharRange(start, last) = &grammar.terminals[i].name {
                    ranges.push((*start as u32, *last as u32));
                }
            }
            grammar.terminal_classes.push(TerminalClassDefinition {
                terminals: vec![i],
                multiterm_counter,
                ranges,
                data_used: true,
            });
        }
        grammar.other_terminal_class_id = grammar.terminal_class_id[grammar.other_terminal_index];

        // check other, error terminals used
        for nonterm in &grammar.nonterminals {
            for rule in &nonterm.rules {
                for token in &rule.tokens {
                    if token.symbol
                        == Symbol::Terminal(TerminalSymbol::Terminal(grammar.other_terminal_index))
                    {
                        grammar.other_used = true;
                    }
                    if token.symbol == Symbol::Terminal(TerminalSymbol::Error) {
                        grammar.error_used = true;
                    }
                }
            }
        }
        let mut allowed_diagnostics: HashMap<String, Vec<Option<ResolvedAllowTarget>>> =
            HashMap::default();
        for (allowed_loc, target) in grammar_args.allowed_diagnostics {
            let name = allowed_loc.value().as_str();
            if !crate::error::ALLOW_DIAGNOSTICS.contains(&name) {
                return Err(ParseError::InvalidAllowDiagnostic {
                    location: allowed_loc.location(),
                    name: name.to_owned(),
                });
            }
            let scopes = allowed_diagnostics.entry(name.to_owned()).or_default();
            if matches!(name, "shift_reduce_conflict" | "reduce_reduce_conflict")
                && let Some(target) = &target
            {
                grammar
                    .conflict_exceptions
                    .push(super::table_warnings::ConflictException {
                        diagnostic: allowed_loc,
                        location: target.location(),
                        index: scopes.len(),
                    });
            }
            let resolved_target = match target {
                None => None,
                Some(t) => Some(t.resolve(&mut grammar)?),
            };
            scopes.push(resolved_target);
        }

        grammar.allowed_diagnostics = allowed_diagnostics;

        Ok(grammar)
    }
}

/// Checks if the first token in the token stream is the identifier `box`.
/// If it is, returns `(true, stripped_stream)`. Otherwise, returns `(false, original_stream)`.
pub(crate) fn check_and_strip_box(stream: TokenStream) -> (bool, TokenStream) {
    let mut iter = stream.clone().into_iter();
    if let Some(proc_macro2::TokenTree::Ident(ident)) = iter.next() {
        if ident.to_string() == "box" {
            let rest: TokenStream = iter.collect();
            return (true, rest);
        }
    }
    (false, stream)
}

fn is_placeholder_type(ruletype: &Option<TokenStream>) -> bool {
    if let Some(ts) = ruletype {
        let (_, stripped) = check_and_strip_box(ts.clone());
        let mut it = stripped.into_iter();
        if let Some(proc_macro2::TokenTree::Ident(ident)) = it.next() {
            if ident.to_string() == "_" && it.next().is_none() {
                return true;
            }
        }
    }
    false
}

// Some specialized emitters recognize only explicit integer ranges. This
// is a storage heuristic. All location types permit regrouping spans.
pub(super) fn is_integer_range(ty: &TokenStream) -> bool {
    let Ok(path) = syn::parse2::<syn::Path>(ty.clone()) else {
        return false;
    };
    let mut parts = path.segments.iter();
    let (Some(root), Some(ops), Some(range), None) =
        (parts.next(), parts.next(), parts.next(), parts.next())
    else {
        return false;
    };
    if !(root.ident == "std" || root.ident == "core")
        || ops.ident != "ops"
        || range.ident != "Range"
        || !root.arguments.is_none()
        || !ops.arguments.is_none()
    {
        return false;
    }
    let syn::PathArguments::AngleBracketed(args) = &range.arguments else {
        return false;
    };
    let Some(syn::GenericArgument::Type(syn::Type::Path(bound))) = args.args.first() else {
        return false;
    };
    args.args.len() == 1
        && bound.qself.is_none()
        && bound.path.get_ident().is_some_and(|id| {
            matches!(
                id.to_string().as_str(),
                "usize"
                    | "u8"
                    | "u16"
                    | "u32"
                    | "u64"
                    | "u128"
                    | "isize"
                    | "i8"
                    | "i16"
                    | "i32"
                    | "i64"
                    | "i128"
            )
        })
}

/// Strip the extra delimiter of an escaped integer only after parsing.
/// The editor still sees both pairs of braces. Migrated actions emit the
/// same Rust as before, including on targets that deny unused braces.
fn unescape_numeric_action(action: TokenStream) -> TokenStream {
    use proc_macro2::{Delimiter, TokenTree};
    let mut tokens = action.clone().into_iter();
    if let Some(TokenTree::Group(outer)) = tokens.next()
        && tokens.next().is_none()
        && outer.delimiter() == Delimiter::Brace
    {
        let mut body = outer.stream().into_iter();
        if let Some(TokenTree::Group(inner)) = body.next()
            && body.next().is_none()
            && inner.delimiter() == Delimiter::Brace
        {
            let mut value = inner.stream().into_iter();
            if let Some(TokenTree::Literal(literal)) = value.next()
                && value.next().is_none()
                && literal
                    .to_string()
                    .bytes()
                    .all(|c| c.is_ascii_digit() || c == b'_')
            {
                return outer.stream();
            }
        }
    }
    action
}

struct PositionalRead {
    position: usize,
    dollar: proc_macro2::Span,
    number: proc_macro2::Span,
}

fn rename_tokenstream_recursive(
    ts: TokenStream,
    production_len: Option<usize>,
    span_manager: &mut SpanManager,
    mut reads: Option<&mut Vec<PositionalRead>>,
) -> Result<TokenStream, ParseError> {
    let num_tokens = production_len.unwrap_or_default();
    let mut new_ts = TokenStream::new();
    let mut prefix = Prefix::default();
    let mut it = ts.into_iter().peekable();
    while let Some(token) = it.next() {
        let previous = prefix.advance(&token);
        match token {
            proc_macro2::TokenTree::Punct(punct) => {
                if punct.as_char() == '@' {
                    // found '@', check next token
                    match it.peek() {
                        Some(proc_macro2::TokenTree::Ident(ident)) => {
                            // rename to '__rustylr_location_{varname}'
                            let new_ident = format_ident!("__rustylr_location_{}", ident);
                            new_ts.extend([proc_macro2::TokenTree::Ident(new_ident)]);
                            it.next(); // consume the ident
                        }
                        Some(proc_macro2::TokenTree::Punct(next_punct)) => {
                            if next_punct.as_char() == '$' {
                                // found '@$', rename to '__rustylr_location0'
                                new_ts.extend([proc_macro2::TokenTree::Ident(format_ident!(
                                    "__rustylr_location0"
                                ))]);
                                it.next(); // consume the next punct
                            } else {
                                // just a punct
                                new_ts.extend([proc_macro2::TokenTree::Punct(punct)]);
                            }
                        }
                        Some(proc_macro2::TokenTree::Literal(lit)) => {
                            let lit_str = lit.to_string();
                            if let Ok(n) = lit_str.parse::<usize>() {
                                if n == 0 {
                                    // '@0' -> rename to '__rustylr_location0' (self location)
                                    new_ts.extend([proc_macro2::TokenTree::Ident(format_ident!(
                                        "__rustylr_location0"
                                    ))]);
                                    it.next(); // consume the literal
                                } else {
                                    // '@n' where n > 0
                                    if n <= num_tokens {
                                        let new_ident =
                                            format_ident!("__rustylr_location_{}", n - 1);
                                        new_ts.extend([proc_macro2::TokenTree::Ident(new_ident)]);
                                        it.next(); // consume the literal
                                    } else {
                                        let span_idx = span_manager.add_span(punct.span());
                                        span_manager.add_span(lit.span());
                                        let loc = Location::Range(span_idx, span_idx + 2);
                                        return Err(ParseError::BisonVariableOutOfRange {
                                            location: loc,
                                            name: format!("@{}", n),
                                            max: num_tokens,
                                        });
                                    }
                                }
                            } else {
                                new_ts.extend([proc_macro2::TokenTree::Punct(punct)]);
                            }
                        }
                        _ => {
                            // just a punct, no ident after it
                            new_ts.extend([proc_macro2::TokenTree::Punct(punct)]);
                        }
                    }
                } else if punct.as_char() == '$' {
                    // found '$', check next token
                    match it.peek() {
                        Some(proc_macro2::TokenTree::Literal(lit)) => {
                            let lit_str = lit.to_string();
                            if let Ok(n) = lit_str.parse::<usize>() {
                                if n == 0 {
                                    let span_idx = span_manager.add_span(punct.span());
                                    span_manager.add_span(lit.span());
                                    let loc = Location::Range(span_idx, span_idx + 2);
                                    return Err(ParseError::BisonVariableZero(loc));
                                } else {
                                    if n <= num_tokens {
                                        if let Some(reads) = &mut reads {
                                            reads.push(PositionalRead {
                                                position: n,
                                                dollar: punct.span(),
                                                number: lit.span(),
                                            });
                                        }
                                        prefix = Prefix::Ordinary;
                                        let new_ident = format_ident!("__rustylr_data_{}", n - 1);
                                        new_ts.extend([proc_macro2::TokenTree::Ident(new_ident)]);
                                        it.next(); // consume the literal
                                    } else {
                                        let span_idx = span_manager.add_span(punct.span());
                                        span_manager.add_span(lit.span());
                                        let loc = Location::Range(span_idx, span_idx + 2);
                                        return Err(ParseError::BisonVariableOutOfRange {
                                            location: loc,
                                            name: format!("${}", n),
                                            max: num_tokens,
                                        });
                                    }
                                }
                            } else {
                                new_ts.extend([proc_macro2::TokenTree::Punct(punct)]);
                            }
                        }
                        _ => {
                            new_ts.extend([proc_macro2::TokenTree::Punct(punct)]);
                        }
                    }
                } else {
                    new_ts.extend([proc_macro2::TokenTree::Punct(punct)]);
                }
            }
            proc_macro2::TokenTree::Group(group) => {
                let mut new_group = proc_macro2::Group::new(
                    group.delimiter(),
                    // Preserve macro substitutions without assuming that the
                    // expanded tokens are evaluated as Rust expressions.
                    rename_tokenstream_recursive(
                        group.stream(),
                        production_len,
                        span_manager,
                        if matches!(previous, Prefix::Bang | Prefix::OpaqueGroup) {
                            None
                        } else {
                            reads.as_deref_mut()
                        },
                    )?,
                );
                // Preserve the action boundary. An identifier interpolated by
                // a macro can come from outside the block that surrounds it.
                new_group.set_span(group.span());
                let new_group = proc_macro2::TokenTree::Group(new_group);
                new_ts.extend([new_group]);
            }
            // A macro_rules wrapper may forward the action from a
            // different hygiene context than the lr1! invocation. Resolve
            // only implicit merge bindings where their declarations are
            // generated, preserving the user's source locations.
            proc_macro2::TokenTree::Ident(mut ident)
                if production_len.is_none()
                    && matches!(ident.to_string().as_str(), "lhs" | "rhs") =>
            {
                ident.set_span(ident.span().resolved_at(proc_macro2::Span::call_site()));
                new_ts.extend([proc_macro2::TokenTree::Ident(ident)]);
            }
            token => {
                new_ts.extend([token]);
            }
        }
    }
    Ok(new_ts)
}
