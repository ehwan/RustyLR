use proc_macro2::Span;
use proc_macro2::TokenStream;

use quote::quote_spanned;

use crate::grammar::{Terminal, TerminalClass};
use crate::parser::args::IdentOrLiteral;
use crate::parser::location::Located;
use crate::parser::location::Location;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::builder::ConflictCounterexample;
use rusty_lr_core::production::ShiftReduceOrder;

/// Failure while parsing a grammar specification.
#[derive(Debug)]
pub enum ParseArgError {
    /// The grammar parser could not obtain storage. No input span is available.
    Allocation(rusty_lr_core::parser::AllocationError),
    /// Syntax diagnostics with a location in the failed branch's span table.
    MacroLineParse { location: Location, message: String },
}

#[derive(Debug)]
pub enum ArgError {
    /// multiple %moduleprefix in the same grammar
    MultipleModulePrefixDefinition(Vec<Location>),
    /// multiple %error in the same grammar
    MultipleErrorDefinition(Vec<Location>),
    /// multiple %tokentype in the same grammar
    MultipleTokenTypeDefinition(Vec<Location>),
    /// multiple %start in the same grammar
    MultipleStartDefinition(Vec<Location>),
    /// multiple %prec in the same rule
    MultiplePrecDefinition(Vec<Location>),
    /// multiple %dprec in the same rule
    MultipleDPrecDefinition(Vec<Location>),
    /// multiple %location in the same grammar
    MultipleLocationDefinition(Vec<Location>),

    StartNotDefined,
    TokenTypeNotDefined,

    /// duplicated name for terminal symbols or non-terminal symbols
    MultipleNameDefinition(String, Vec<Location>),

    /// can't use reserved keyword as token name
    ReservedName(Vec<Located<String>>),

    /// Duplicate start symbol defined
    DuplicateStartSymbol {
        location: Location,
        name: String,
    },
}

#[derive(Debug)]
pub enum ParseError {
    /// different reduce type applied to the same terminal symbol
    MultipleReduceDefinition(Vec<Located<rusty_lr_core::production::Associativity>>),

    InvalidTerminalRange {
        location: Location,
        start: (Located<String>, Terminal),
        end: (Located<String>, Terminal),
    },

    /// name given to %start not defined
    StartNonTerminalNotDefined(Location),

    TableConstruction {
        location: Location,
        reason: String,
    },
    NullableSepOperand {
        location: Location,
        kind: &'static str,
    },
    UnproductiveStart {
        location: Location,
        name: String,
    },
    ReductionCycle {
        location: Location,
        productions: Vec<String>,
        lookahead: String,
    },

    /// unknown terminal symbol name
    TerminalNotDefined(Location),

    /// not supported literal type
    UnsupportedLiteralType(Location),

    /// range in literal terminal set is not valid; [first, last] with first > last
    InvalidLiteralRange(Location),

    /// TokenType in Literal mode is not supported
    TokenInLiteralMode(Vec<Location>),

    /// conflicts in precedence definition
    MultiplePrecedenceOrderDefinition(Vec<Location>),

    /// Precedence not defined for the given token
    PrecedenceNotDefined(IdentOrLiteral),

    /// ReduceAction must be defined but not defined
    RuleTypeDefinedButActionNotDefined {
        nonterm: Location,
        rule: Location,
        ambiguous_count: Option<usize>,
    },

    /// Only terminal or terminal set is allowed
    OnlyTerminalSet(Location),

    /// unknown non-terminal symbol name
    NonTerminalNotDefined(Location),

    /// only 'usize' literal is allowed for %dprec
    OnlyUsizeLiteral(Location),

    /// bison variable $0 is not supported
    BisonVariableZero(Location),

    /// bison variable is out of range
    BisonVariableOutOfRange {
        location: Location,
        name: String,
        max: usize,
    },

    /// Inference failed at a result type declaration, normally the `(_)` group.
    /// Use [`crate::grammar::Grammar::from_grammar_args_with_diagnostics`] for
    /// alternative types and the dependency path to this declaration.
    TypeInferenceFailed(Location),

    /// Token classification is shared by every context allocator.
    AllocatorInTokenType(Location),

    /// Circular dependency detected in variable substitution
    CircularDependency {
        location: Location,
        path: Vec<String>,
    },

    /// Maximum variable substitution depth exceeded
    MaxSubstitutionDepthExceeded {
        location: Location,
        max_depth: usize,
    },

    InvalidMerge {
        location: Location,
        message: String,
    },

    /// unknown diagnostic name allowed
    InvalidAllowDiagnostic {
        location: Location,
        name: String,
    },

    /// a nullable production can be reduced forever in GLR without consuming input
    GlrNullableReduceCycle {
        location: Location,
        nullable_rule: String,
        state: usize,
        reason: String,
        help: String,
    },
}
impl ArgError {
    pub fn to_compile_error(
        &self,
        span_manager: &crate::parser::location::SpanManager,
    ) -> TokenStream {
        let mut output = TokenStream::new();
        let message = self.short_message();
        for loc in self.locations() {
            for span in span_manager.get_spans_in_location(&loc) {
                output.extend(quote_spanned! {
                    span=>
                    compile_error!(#message);
                });
            }
        }
        output
    }

    pub fn locations(&self) -> Vec<Location> {
        match self {
            ArgError::MultipleModulePrefixDefinition(locs)
            | ArgError::MultipleErrorDefinition(locs)
            | ArgError::MultipleTokenTypeDefinition(locs)
            | ArgError::MultipleLocationDefinition(locs)
            | ArgError::MultipleStartDefinition(locs)
            | ArgError::MultiplePrecDefinition(locs)
            | ArgError::MultipleDPrecDefinition(locs) => locs.clone(),
            ArgError::MultipleNameDefinition(_, locs) => locs.clone(),
            ArgError::ReservedName(names) => names.iter().map(|name| name.location()).collect(),
            ArgError::DuplicateStartSymbol { location, .. } => vec![*location],
            _ => vec![Location::default()],
        }
    }

    pub fn short_message(&self) -> String {
        match self {
            ArgError::MultipleModulePrefixDefinition(_) => {
                "Multiple %moduleprefix definition".into()
            }
            ArgError::MultipleErrorDefinition(_) => "Multiple %error definition".into(),
            ArgError::MultipleTokenTypeDefinition(_) => "Multiple %tokentype definition".into(),
            ArgError::MultipleLocationDefinition(_) => "Multiple %location definition".into(),
            ArgError::MultipleStartDefinition(_) => "Multiple %start definition".into(),
            ArgError::MultiplePrecDefinition(_) => "Multiple %prec definition".into(),
            ArgError::MultipleDPrecDefinition(_) => "Multiple %dprec definition".into(),
            ArgError::StartNotDefined => "Start rule not defined\n>>> %start <rule_name>;".into(),
            ArgError::TokenTypeNotDefined => {
                "Token type not defined\n>>> %tokentype <token_type_name>;".into()
            }
            ArgError::MultipleNameDefinition(name, _) => {
                format!("Duplicated name for terminal or non-terminal: {}", name)
            }
            ArgError::ReservedName(_) => "This name is reserved and cannot be used".into(),
            ArgError::DuplicateStartSymbol { name, .. } => {
                format!("Duplicate start symbol definition: `{}`", name)
            }
        }
    }
}
impl ParseArgError {
    pub fn to_compile_error(
        &self,
        span_manager: &crate::parser::location::SpanManager,
    ) -> TokenStream {
        let mut output = TokenStream::new();
        let message = self.short_message();
        let location = self.location();
        for span in span_manager.get_spans_in_location(&location) {
            output.extend(quote_spanned! {
                span=>
                compile_error!(#message);
            });
        }
        output
    }

    /// Returns the byte range `[start, end)` of the error location in the source.
    pub fn location(&self) -> Location {
        match self {
            ParseArgError::Allocation(_) => Location::CallSite,
            ParseArgError::MacroLineParse { location, .. } => *location,
        }
    }

    pub fn short_message(&self) -> String {
        match self {
            ParseArgError::Allocation(error) => error.to_string(),
            ParseArgError::MacroLineParse { message, .. } => message.clone(),
        }
    }
}

fn numeric_action_hint(count: usize) -> String {
    format!(
        "Interpreting '{{{count}}}' as repetition. To return the number {count} from a reduce action, write '{{{{ {count} }}}}'"
    )
}

impl ParseError {
    pub fn to_compile_error(
        &self,
        span_manager: &crate::parser::location::SpanManager,
    ) -> TokenStream {
        let mut output = TokenStream::new();
        let message = self.short_message();
        // A production often spans several tokens. Emit its cycle diagnostic once.
        if let ParseError::ReductionCycle { location, .. } = self {
            let span = span_manager.get_span_in_location(location);
            return quote_spanned! {span=> compile_error!(#message);};
        }
        for loc in self.locations() {
            for span in span_manager.get_spans_in_location(&loc) {
                output.extend(quote_spanned! {
                    span=>
                    compile_error!(#message);
                });
            }
        }
        output
    }

    pub fn locations(&self) -> Vec<Location> {
        match self {
            ParseError::MultipleReduceDefinition(locations) => {
                locations.iter().map(Located::location).collect()
            }

            ParseError::InvalidTerminalRange { location, .. } => vec![*location],

            ParseError::TableConstruction { location, .. }
            | ParseError::NullableSepOperand { location, .. }
            | ParseError::UnproductiveStart { location, .. }
            | ParseError::ReductionCycle { location, .. } => vec![*location],
            ParseError::StartNonTerminalNotDefined(loc) => vec![*loc],

            ParseError::TerminalNotDefined(loc) => vec![*loc],

            ParseError::UnsupportedLiteralType(loc) => vec![*loc],

            ParseError::InvalidLiteralRange(loc) => vec![*loc],

            ParseError::TokenInLiteralMode(locs) => locs.clone(),

            ParseError::MultiplePrecedenceOrderDefinition(locations) => locations.clone(),
            ParseError::PrecedenceNotDefined(name) => vec![name.location()],

            ParseError::RuleTypeDefinedButActionNotDefined { nonterm, rule, .. } => {
                vec![*nonterm, *rule]
            }
            ParseError::OnlyTerminalSet(location) => vec![*location],
            ParseError::NonTerminalNotDefined(loc) => vec![*loc],
            ParseError::OnlyUsizeLiteral(loc) => vec![*loc],
            ParseError::BisonVariableZero(loc) => vec![*loc],
            ParseError::BisonVariableOutOfRange { location, .. } => vec![*location],
            ParseError::TypeInferenceFailed(location) => vec![*location],
            ParseError::AllocatorInTokenType(location) => vec![*location],
            ParseError::CircularDependency { location, .. } => vec![*location],
            ParseError::MaxSubstitutionDepthExceeded { location, .. } => vec![*location],
            ParseError::InvalidMerge { location, .. } => vec![*location],
            ParseError::InvalidAllowDiagnostic { location, .. } => vec![*location],
            ParseError::GlrNullableReduceCycle { location, .. } => vec![*location],
        }
    }

    pub fn short_message(&self) -> String {
        match self {
            ParseError::MultipleReduceDefinition(_) => {
                "Different reduce type (%left and %right) applied to the same terminal symbol".to_string()
            }

            ParseError::InvalidTerminalRange { location: _, start, end } => {
                format!(
                    "Invalid terminal range: [{}({}) - {}({})]",
                    start.0, start.1, end.0, end.1
                )
            }

            ParseError::TableConstruction { reason, .. } => format!("Could not construct the parsing table ({reason})"),
            ParseError::NullableSepOperand { kind, .. } => format!(
                "The {kind} in `$sep` with `trailing` can match empty input. Use a {kind} that consumes at least one token."
            ),
            ParseError::UnproductiveStart { name, .. } => format!(
                "Start symbol `{name}` cannot derive a finite token sequence. Add a terminating production or choose another start symbol."
            ),
            ParseError::ReductionCycle { productions, lookahead, .. } => format!(
                "Reduction cycle on {lookahead} involving `{}` can repeat without consuming input. Remove the cycle or make the recursive path consume a token.", productions.join("`, `")
            ),
            ParseError::StartNonTerminalNotDefined(_) => {
                "Name given to %start not defined".to_string()
            }

            ParseError::TerminalNotDefined(_) => {
                "Unknown terminal symbol name".to_string()
            }

            ParseError::UnsupportedLiteralType(_) => {

                format!("This literal type is not supported. Use string literal (e.g. 'a', \"abc\", b'a' or b\"abc\") instead")
            }

            ParseError::InvalidLiteralRange(_)=>"Invalid literal range: [first, last] with first > last".to_string(),


            ParseError::TokenInLiteralMode(_) => {
                "%token with %tokentype `char` or `u8` is not supported. Use character literal (e.g. 'a' or b'a') instead"
                    .to_string()
            }

            ParseError::MultiplePrecedenceOrderDefinition(_) => {
                "Multiple precedence order definition for the same token".to_string()
            }

            ParseError::PrecedenceNotDefined(_) => {
                "Precedence not defined for the given token".to_string()
            }


            ParseError::RuleTypeDefinedButActionNotDefined { ambiguous_count: Some(count), .. } => {
                format!("A reduce action is required. {}", numeric_action_hint(*count))
            }
            ParseError::RuleTypeDefinedButActionNotDefined { .. } => {
                "ReduceAction must be defined for this rule".into()
            }
            ParseError::OnlyTerminalSet(_) => "Only terminal or terminal set is allowed".into(),
            ParseError::NonTerminalNotDefined(_) => {
                "Unknown non-terminal symbol name".to_string()
            }
            ParseError::OnlyUsizeLiteral(_) => "Only 'usize' literal is allowed for %dprec".into(),
            ParseError::BisonVariableZero(_) => "bison variable $0 is not supported".into(),
            ParseError::BisonVariableOutOfRange { name, max, .. } => {
                format!("bison variable {} is out of range (max: {})", name, max)
            }
            ParseError::TypeInferenceFailed(_) => {
                "Cannot infer a common result type for `_`. Specify the nonterminal type explicitly.".to_string()
            }
            ParseError::AllocatorInTokenType(_) => {
                "`%tokentype` cannot depend on `$allocator`. Use a concrete token type shared by all contexts.".into()
            }
            ParseError::CircularDependency { path, .. } => {
                format!(
                    "Circular dependency detected in variable substitutions: {}",
                    path.join(" -> ")
                )
            }
            ParseError::MaxSubstitutionDepthExceeded { max_depth, .. } => {
                format!(
                    "Maximum variable substitution depth ({}) exceeded",
                    max_depth
                )
            }
            ParseError::InvalidMerge { message, .. } => message.clone(),
            ParseError::InvalidAllowDiagnostic { name, .. } => {
                format!("unknown diagnostic name: `{}`", name)
            }
            ParseError::GlrNullableReduceCycle {
                nullable_rule,
                reason,
                ..
            } => {
                format!(
                    "Nullable reduce cycle cannot be expanded safely: `{}` ({})",
                    nullable_rule, reason
                )
            }
        }
    }
}

/// Diagnostic names accepted by `%allow`.
pub const ALLOW_DIAGNOSTICS: &[&str] = &[
    "nonterm_unreachable",
    "nonterm_unproductive",
    "unused_nonterm_data",
    "ambiguous_repetition",
    "deprecated_directive",
    "binding_shadow",
    "valueless_reference",
    "empty_terminal_set",
    "mixed_case_range",
    "overlapping_set_items",
    "ambiguous_binding",
    "unused_binding",
    "unused_conflict_allow",
    "unused_associativity",
    "unused_precedence_symbol",
    "unused_prec_override",
    "empty_alternative",
    "nullable_list_item",
    "unused_precedence",
    "list_allocator",
    "substitution_typo",
    "unused_terminals",
    "terminals_merged",
    "redundant_rule_removed",
    "unit_production_eliminated",
    "optional_expanded",
    "recursive_merge",
    "reduce_reduce_conflict_resolved",
    "shift_reduce_conflict_resolved",
    "shift_reduce_conflict",
    "reduce_reduce_conflict",
];

/// Represents various compilation warnings encountered during grammar analysis
/// and parser generation (e.g., unused symbols, cycles, etc.).
#[derive(Debug, Clone)]
pub enum Warning {
    /// An obsolete directive recognized only to diagnose existing grammars.
    DeprecatedDirective {
        location: Location,
        message: &'static str,
    },
    /// A positional reference reads a nonterminal without a result type.
    ValuelessReference {
        nonterm_name: Located<String>,
        position: usize,
        symbol: Located<String>,
        location: Location,
    },
    /// No concrete token can match this set.
    EmptyTerminalSet {
        nonterm_name: Located<String>,
        location: Location,
    },
    /// An ASCII range crosses the punctuation between Z and a.
    MixedCaseRange {
        nonterm_name: Located<String>,
        location: Location,
        letters: String,
    },
    /// Two items in one terminal set include a common terminal.
    OverlappingSetItems {
        nonterm_name: Located<String>,
        location: Location,
        previous: Location,
        example: String,
    },
    /// A named read selects the last of several positions, at least one implicit.
    AmbiguousBinding {
        nonterm_name: Located<String>,
        name: String,
        location: Location,
        first: Location,
        last: Location,
        position: usize,
    },
    /// Neither the value nor the location of an explicitly named slot is used.
    UnusedBinding {
        nonterm_name: Located<String>,
        binding: Located<String>,
    },
    /// A targeted conflict exception matched no unresolved cell.
    UnusedConflictAllow {
        diagnostic: Located<String>,
        location: Location,
    },
    /// The level was compared, but never against itself.
    UnusedAssociativity {
        level: usize,
        representative: String,
        location: Location,
    },
    /// Other members of this level participated in precedence comparisons.
    UnusedPrecedenceSymbol {
        symbol: IdentOrLiteral,
    },
    /// No comparison used this production's explicit precedence.
    UnusedPrecOverride {
        nonterm_name: Located<String>,
        location: Location,
    },
    /// A bare empty alternative between two vertical bars.
    EmptyAlternative {
        nonterm_name: Located<String>,
        location: Location,
    },
    /// A one-or-more separated list whose item can derive the empty string.
    NullableListItem {
        nonterm_name: Located<String>,
        location: Location,
    },
    /// No shift/reduce pair compared this declaration's precedence level.
    UnusedPrecedence {
        level: usize,
        representative: String,
        location: Location,
    },
    /// An alternative explicitly binds the same name more than once.
    BindingShadow {
        nonterm_name: Located<String>,
        binding: Located<String>,
        previous: Location,
    },
    /// An unresolved substitution has one close match. Its tokens are preserved.
    SubstitutionTypo {
        name: Located<String>,
        candidate: String,
    },
    ListAllocator {
        nonterm_name: Located<String>,
        item: String,
        location: Location,
    },
    AmbiguousRepetition {
        nonterm_name: Located<String>,
        count: usize,
        location: Location,
    },
    NonTermUnreachable {
        nonterm_name: Located<String>,
    },
    UnusedNonTermData {
        nonterm_name: Located<String>,
    },
    NonTermUnproductive {
        nonterm_name: Located<String>,
    },
    UnusedTerminals {
        class_idx: TerminalClass,
    },
}

impl Warning {
    pub fn name(&self) -> &'static str {
        match self {
            Warning::DeprecatedDirective { .. } => "deprecated_directive",
            Warning::ValuelessReference { .. } => "valueless_reference",
            Warning::EmptyTerminalSet { .. } => "empty_terminal_set",
            Warning::MixedCaseRange { .. } => "mixed_case_range",
            Warning::OverlappingSetItems { .. } => "overlapping_set_items",
            Warning::AmbiguousBinding { .. } => "ambiguous_binding",
            Warning::UnusedBinding { .. } => "unused_binding",
            Warning::UnusedConflictAllow { .. } => "unused_conflict_allow",
            Warning::UnusedAssociativity { .. } => "unused_associativity",
            Warning::UnusedPrecedenceSymbol { .. } => "unused_precedence_symbol",
            Warning::UnusedPrecOverride { .. } => "unused_prec_override",
            Warning::EmptyAlternative { .. } => "empty_alternative",
            Warning::NullableListItem { .. } => "nullable_list_item",
            Warning::UnusedPrecedence { .. } => "unused_precedence",
            Warning::BindingShadow { .. } => "binding_shadow",
            Warning::SubstitutionTypo { .. } => "substitution_typo",
            Warning::ListAllocator { .. } => "list_allocator",
            Warning::AmbiguousRepetition { .. } => "ambiguous_repetition",
            Warning::NonTermUnreachable { .. } => "nonterm_unreachable",
            Warning::UnusedNonTermData { .. } => "unused_nonterm_data",
            Warning::NonTermUnproductive { .. } => "nonterm_unproductive",
            Warning::UnusedTerminals { .. } => "unused_terminals",
        }
    }

    pub fn suggestion(&self, grammar: &crate::grammar::Grammar) -> String {
        match self {
            Warning::DeprecatedDirective { .. } => format!("%allow {};", self.name()),
            Warning::SubstitutionTypo { name, .. } => format!("%allow substitution_typo({name});"),
            Warning::UnusedPrecedence { representative, .. }
            | Warning::UnusedAssociativity { representative, .. } => {
                format!("%allow {}({representative});", self.name())
            }
            Warning::UnusedPrecedenceSymbol { symbol } => {
                format!("%allow {}({});", self.name(), symbol.to_string_repr())
            }
            Warning::UnusedConflictAllow { diagnostic, .. } => {
                format!("%allow {}({diagnostic});", self.name())
            }
            Warning::ValuelessReference { nonterm_name, .. }
            | Warning::EmptyTerminalSet { nonterm_name, .. }
            | Warning::MixedCaseRange { nonterm_name, .. }
            | Warning::OverlappingSetItems { nonterm_name, .. }
            | Warning::AmbiguousBinding { nonterm_name, .. }
            | Warning::UnusedBinding { nonterm_name, .. }
            | Warning::UnusedPrecOverride { nonterm_name, .. }
            | Warning::EmptyAlternative { nonterm_name, .. }
            | Warning::NullableListItem { nonterm_name, .. }
            | Warning::ListAllocator { nonterm_name, .. }
            | Warning::AmbiguousRepetition { nonterm_name, .. }
            | Warning::BindingShadow { nonterm_name, .. }
            | Warning::NonTermUnreachable { nonterm_name }
            | Warning::UnusedNonTermData { nonterm_name }
            | Warning::NonTermUnproductive { nonterm_name } => {
                let name = nonterm_name.value();
                format!("%allow {}({});", self.name(), name)
            }
            Warning::UnusedTerminals { class_idx } => {
                let class_name = grammar.class_pretty_name_abbr(*class_idx);
                format!("%allow {}({});", self.name(), class_name)
            }
        }
    }

    /// Translates the warning into a `TokenStream` containing a compiler warning.
    /// Since Rust does not have a stable `compile_warning!` macro, this leverages
    /// a dummy deprecated struct definition mapped to the source code span
    /// where the warning originated, allowing stable Rust compilers to emit a diagnostic warning.
    pub fn to_compile_warning(
        &self,
        grammar: &crate::grammar::Grammar,
        span_manager: &crate::parser::location::SpanManager,
    ) -> TokenStream {
        if grammar.is_warning_allowed(self) {
            return TokenStream::new();
        }
        let mut message = format!(
            "{} (to ignore, add `{}` to the grammar)",
            self.short_message(grammar),
            self.suggestion(grammar)
        );
        // Stable rustc lints have a single primary span. Include the earlier
        // binding in the message instead of emitting a second warning.
        if let Warning::BindingShadow { previous, .. } = self {
            // Older supported proc_macro2 versions only expose file and
            // line information for compiler spans through proc_macro.
            extern crate proc_macro;
            let span = span_manager.get_span_in_location(previous);
            if proc_macro::is_available() {
                let span = span.unwrap();
                message.push_str(&format!(
                    ". Previous binding at {}:{}:{}",
                    span.file(),
                    span.line(),
                    span.column()
                ));
            } else {
                let start = span.start();
                message.push_str(&format!(
                    ". Previous binding at {}:{}",
                    start.line,
                    start.column + 1
                ));
            }
        }
        // Use just the primary span, even for multi-token ranges and
        // warnings with related locations. Actions can add spans after
        // the macro takes its original snapshot.
        let span = self
            .locations()
            .first()
            .map_or_else(Span::call_site, |loc| {
                grammar.span_manager.get_span_in_location(loc)
            });
        quote_spanned! {
            span=>
            const _: () = {
                #[deprecated(since = "0.0.0", note = #message)]
                struct Warning;
                let _ = Warning;
            };
        }
    }

    /// Source locations in diagnostic order, with the primary location first.
    pub fn locations(&self) -> Vec<Location> {
        match self {
            Warning::ValuelessReference {
                symbol, location, ..
            } => vec![*location, symbol.location()],
            Warning::OverlappingSetItems {
                location, previous, ..
            } => vec![*location, *previous],
            Warning::AmbiguousBinding {
                location,
                first,
                last,
                ..
            } => vec![*location, *first, *last],
            Warning::UnusedBinding { binding, .. } => vec![binding.location()],
            Warning::UnusedPrecedenceSymbol { symbol } => vec![symbol.location()],
            Warning::BindingShadow {
                binding, previous, ..
            } => vec![binding.location(), *previous],
            Warning::SubstitutionTypo { name, .. } => vec![name.location()],
            Warning::DeprecatedDirective { location, .. }
            | Warning::UnusedConflictAllow { location, .. }
            | Warning::EmptyTerminalSet { location, .. }
            | Warning::MixedCaseRange { location, .. }
            | Warning::UnusedAssociativity { location, .. }
            | Warning::UnusedPrecOverride { location, .. }
            | Warning::EmptyAlternative { location, .. }
            | Warning::NullableListItem { location, .. }
            | Warning::UnusedPrecedence { location, .. }
            | Warning::ListAllocator { location, .. }
            | Warning::AmbiguousRepetition { location, .. } => vec![*location],
            Warning::NonTermUnreachable { nonterm_name } => vec![nonterm_name.location()],
            Warning::UnusedNonTermData { nonterm_name } => vec![nonterm_name.location()],
            Warning::NonTermUnproductive { nonterm_name } => vec![nonterm_name.location()],
            Warning::UnusedTerminals { .. } => Vec::new(),
        }
    }

    /// Formats a short diagnostic message describing the warning.
    pub fn short_message(&self, grammar: &crate::grammar::Grammar) -> String {
        match self {
            Warning::DeprecatedDirective { message, .. } => (*message).into(),
            Warning::ValuelessReference {
                symbol, position, ..
            } => format!("`${position}` reads `{symbol}`, which carries no semantic value"),
            Warning::EmptyTerminalSet { .. } => {
                "This terminal set cannot match any input token".into()
            }
            Warning::MixedCaseRange { letters, .. } => format!(
                "This range includes six ASCII punctuation characters between `Z` and `a`. For letters only, use `{letters}`"
            ),
            Warning::OverlappingSetItems { example, .. } => {
                format!("This set already includes `{example}`")
            }
            Warning::AmbiguousBinding { name, position, .. } => format!(
                "Several patterns bind `{name}`. This reference selects position {position}"
            ),
            Warning::UnusedBinding { binding, .. } => {
                format!("Neither the value nor the location of `{binding}` is used")
            }
            Warning::UnusedConflictAllow { diagnostic, .. } => {
                format!("No unresolved `{diagnostic}` matched this `%allow` target")
            }
            Warning::UnusedAssociativity { representative, .. } => format!(
                "The precedence level of `{representative}` never needed an associativity decision"
            ),
            Warning::UnusedPrecedenceSymbol { symbol } => format!(
                "No precedence comparison used `{}` from this level",
                symbol.to_string_repr()
            ),
            Warning::UnusedPrecOverride { nonterm_name, .. } => {
                format!("No shift/reduce comparison used this `%prec` override in `{nonterm_name}`")
            }
            Warning::EmptyAlternative { nonterm_name, .. } => {
                format!("Empty alternative between two `|` separators in `{nonterm_name}`")
            }
            Warning::NullableListItem { nonterm_name, .. } => {
                format!("The one-or-more list in `{nonterm_name}` can match empty input")
            }
            Warning::UnusedPrecedence { representative, .. } => format!(
                "No shift/reduce comparison used the precedence level declared for `{representative}`"
            ),
            Warning::SubstitutionTypo { name, candidate } => {
                format!("Unknown substitution `${name}`. Did you mean `${candidate}`?")
            }
            Warning::ListAllocator {
                nonterm_name, item, ..
            } => format!(
                "`{nonterm_name}` forwards `Vec<{item}, $allocator>`. Standard `Vec<{item}>` defaults to the global allocator. Use `{nonterm_name}(_)` to infer the list type."
            ),
            Warning::BindingShadow { binding, .. } => {
                format!("Repeated explicit binding `{binding}` in this alternative")
            }
            Warning::AmbiguousRepetition { count, .. } => numeric_action_hint(*count),
            Warning::NonTermUnreachable { nonterm_name } => {
                let name = nonterm_name.value();
                format!("Unreachable non-terminal `{name}`: never referenced from any start symbol")
            }
            Warning::UnusedNonTermData { nonterm_name } => {
                let name = nonterm_name.value();
                format!(
                    "Unused semantic value on `{name}`: its data type is never used in any reduce action"
                )
            }
            Warning::NonTermUnproductive { nonterm_name } => {
                let name = nonterm_name.value();
                format!("Unproductive non-terminal `{name}`: cannot derive any sequence of tokens")
            }
            Warning::UnusedTerminals { class_idx } => {
                let members = grammar.format_class_members_summary(*class_idx, true, 5);
                format!("Unused token(s) {members}: defined but never used in any production rule")
            }
        }
    }
}

/// Represents informational diagnostics and details collected during parser construction
/// and conflict resolution (e.g. terminals merged, conflicts resolved, backtraces for GLR).
#[derive(Debug, Clone)]
pub enum Info {
    /// A merged infix production can both shift and reduce its own operator.
    RecursiveMerge {
        nonterm_name: Located<String>,
        production_idx: usize,
    },
    TerminalsMerged {
        class_idx: TerminalClass,
    },
    RedundantRuleRemoved {
        rule_location: Location,
    },
    UnitProductionEliminated {
        nonterm_name: Located<String>,
        rule_location: Location,
    },
    GlrOptionalExpanded {
        nonterm_name: Located<String>,
        rule_location: Location,
        before: String,
        after: Vec<String>,
    },
    ReduceReduceConflictResolved {
        max_priority: usize,
        terms: Vec<TerminalSymbol<TerminalClass>>,
        reduce_rules: Vec<usize>,
        deleted_rules: Vec<usize>,
        counterexamples: Vec<ConflictCounterexample<TerminalSymbol<TerminalClass>, usize>>,
    },
    ShiftReduceConflictResolvedShift {
        term: TerminalSymbol<TerminalClass>,
        shift_prec: usize,
        shift_rules: Vec<usize>,
        reduce_rules: Vec<(usize, usize)>,
        counterexamples: Vec<ConflictCounterexample<TerminalSymbol<TerminalClass>, usize>>,
    },
    ShiftReduceConflictResolvedReduce {
        term: TerminalSymbol<TerminalClass>,
        shift_prec: usize,
        shift_rules: Vec<usize>,
        reduce_rules: Vec<(usize, usize)>,
        counterexamples: Vec<ConflictCounterexample<TerminalSymbol<TerminalClass>, usize>>,
    },
    ShiftReduceConflictGLR {
        coverage: rusty_lr_core::builder::ConflictCoverage,
        term: TerminalSymbol<TerminalClass>,
        shift_rules: Vec<usize>,
        shift_rules_backtrace: Vec<String>,
        reduce_rules: Vec<(usize, Vec<String>)>,
        shift_reduce_order: ShiftReduceOrder,
        counterexamples: Vec<ConflictCounterexample<TerminalSymbol<TerminalClass>, usize>>,
    },
    ReduceReduceConflictGLR {
        coverage: rusty_lr_core::builder::ConflictCoverage,
        terms: Vec<TerminalSymbol<TerminalClass>>,
        reduce_rules: Vec<(usize, Vec<String>)>,
        counterexamples: Vec<ConflictCounterexample<TerminalSymbol<TerminalClass>, usize>>,
    },
}

impl Info {
    pub fn is_glr_conflict(&self) -> bool {
        matches!(
            self,
            Self::ShiftReduceConflictGLR { .. } | Self::ReduceReduceConflictGLR { .. }
        )
    }

    pub fn name(&self) -> &'static str {
        match self {
            Info::TerminalsMerged { .. } => "terminals_merged",
            Info::RedundantRuleRemoved { .. } => "redundant_rule_removed",
            Info::UnitProductionEliminated { .. } => "unit_production_eliminated",
            Info::GlrOptionalExpanded { .. } => "optional_expanded",
            Info::RecursiveMerge { .. } => "recursive_merge",
            Info::ReduceReduceConflictResolved { .. } => "reduce_reduce_conflict_resolved",
            Info::ShiftReduceConflictResolvedShift { .. } => "shift_reduce_conflict_resolved",
            Info::ShiftReduceConflictResolvedReduce { .. } => "shift_reduce_conflict_resolved",
            Info::ShiftReduceConflictGLR { .. } => "shift_reduce_conflict",
            Info::ReduceReduceConflictGLR { .. } => "reduce_reduce_conflict",
        }
    }

    pub fn suggestion(&self, grammar: &crate::grammar::Grammar) -> String {
        let terminal_target = |term: &TerminalSymbol<TerminalClass>| match term {
            TerminalSymbol::Terminal(t)
                if grammar.terminal_classes[*t].terminals.as_slice()
                    == [grammar.other_terminal_index] =>
            {
                // The display label <Others> is not an identifier. Express the
                // complement using the terminal set syntax accepted by %allow.
                let names = (0..grammar.terminals.len())
                    .filter(|&i| i != grammar.other_terminal_index)
                    .map(|i| grammar.term_pretty_name(i))
                    .collect::<Vec<_>>();
                format!("[^{}]", names.join(" "))
            }
            TerminalSymbol::Terminal(t) => grammar.class_pretty_name_abbr(*t),
            TerminalSymbol::Error => "error".to_string(),
            TerminalSymbol::Eof => "$".to_string(),
            TerminalSymbol::VirtualStart(i) => format!("start_branch_{i}"),
        };
        match self {
            Info::UnitProductionEliminated { nonterm_name, .. }
            | Info::RecursiveMerge { nonterm_name, .. }
            | Info::GlrOptionalExpanded { nonterm_name, .. } => {
                let name = nonterm_name.value();
                format!("%allow {}({});", self.name(), name)
            }
            Info::RedundantRuleRemoved { rule_location } => {
                let mut name = String::new();
                for nonterm in &grammar.nonterminals {
                    for rule in &nonterm.rules {
                        if rule.location() == *rule_location {
                            name = nonterm.name.value().clone();
                            break;
                        }
                    }
                }
                if name.is_empty() {
                    format!("%allow {};", self.name())
                } else {
                    format!("%allow {}({});", self.name(), name)
                }
            }
            Info::TerminalsMerged { class_idx } => {
                let class_name = format!(
                    "TerminalClass{}",
                    grammar.terminal_classes[*class_idx].multiterm_counter
                );
                format!("%allow {}({});", self.name(), class_name)
            }
            Info::ReduceReduceConflictResolved { reduce_rules, .. } => {
                if let Some(&r) = reduce_rules.first() {
                    if let Some((nonterm, _)) = grammar.get_rule_by_id(r) {
                        return format!("%allow {}({});", self.name(), nonterm.name.value());
                    }
                }
                format!("%allow {};", self.name())
            }
            Info::ShiftReduceConflictResolvedShift { term, .. }
            | Info::ShiftReduceConflictResolvedReduce { term, .. }
            | Info::ShiftReduceConflictGLR { term, .. } => {
                format!("%allow {}({});", self.name(), terminal_target(term))
            }
            Info::ReduceReduceConflictGLR { terms, .. } => {
                if let Some(term) = terms.first() {
                    return format!("%allow {}({});", self.name(), terminal_target(term));
                }
                format!("%allow {};", self.name())
            }
        }
    }
}
