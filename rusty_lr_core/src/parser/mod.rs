pub mod allocation;
mod report;
#[cfg(feature = "source")]
mod source;
pub use allocation::{AllocationError, Failure};
pub use report::{ErrorKind, Report, SpannedError};
#[cfg(feature = "source")]
pub use source::SourceReport;
/// Depth-first parsing contexts and branch errors.
pub mod nondeterministic;

pub mod input;

pub mod semantic_value;
pub mod value_sizes;

/// module for auto-generated types of non-terminals representation
pub mod nonterminal;

pub mod terminalclass;

mod fold;
pub mod state;
pub mod table;

/// Gets the `rusty_lr_parser` version expected by this runtime crate.
///
/// Generated parsers are compatible when the major and minor components match.
#[doc(hidden)]
pub fn __expected_rusty_lr_parser_version() -> (usize, usize, usize) {
    crate::versions::EXPECTED_RUSTY_LR_PARSER_VERSION
}

/// Asserts that generated code was emitted by a compatible `rusty_lr_parser`.
#[doc(hidden)]
pub fn __assert_rusty_lr_parser_version_compatible(
    emitted_parser: (usize, usize, usize),
    emitted_rustylr: (usize, usize, usize),
    emitted_rusty_lr: (usize, usize, usize),
) {
    let expected = __expected_rusty_lr_parser_version();
    if emitted_parser.0 != expected.0 || emitted_parser.1 != expected.1 {
        let rusty_lr = crate::versions::COMPATIBLE_RUSTY_LR_VERSION;
        let rustylr = crate::versions::COMPATIBLE_RUSTYLR_VERSION;
        if emitted_parser == (0, 0, 0) {
            panic!(
                "RustyLR generated parser version mismatch: this generated parser does not \
                 report a compatible generator version. Version compatibility is not satisfied. \
                 Use rusty_lr {}.{}.x, or re-emit the parser with rustylr {}.{}.x.",
                rusty_lr.0, rusty_lr.1, rustylr.0, rustylr.1
            );
        }
        if emitted_rustylr != (0, 0, 0) && emitted_rusty_lr != (0, 0, 0) {
            panic!(
                "RustyLR generated parser version mismatch: this generated parser was emitted \
                 by rustylr {}.{}.{}, targeting rusty_lr {}.{}.{}, but this runtime is \
                 compatible with parsers emitted by rustylr {}.{}.x. Version compatibility is \
                 not satisfied. Use rusty_lr {}.{}.x, or re-emit the parser with rustylr {}.{}.x.",
                emitted_rustylr.0,
                emitted_rustylr.1,
                emitted_rustylr.2,
                emitted_rusty_lr.0,
                emitted_rusty_lr.1,
                emitted_rusty_lr.2,
                rustylr.0,
                rustylr.1,
                emitted_rusty_lr.0,
                emitted_rusty_lr.1,
                rustylr.0,
                rustylr.1
            );
        }
        panic!(
            "RustyLR generated parser version mismatch: this generated parser was emitted \
             by an incompatible rustylr version. Version compatibility is not satisfied. \
             Use rusty_lr {}.{}.x, or re-emit the parser with rustylr {}.{}.x.",
            rusty_lr.0, rusty_lr.1, rustylr.0, rustylr.1
        );
    }
}

/// A trait for Parser that holds the entire parser table.
/// This trait will be automatically implemented by rusty_lr
pub trait Parser {
    /// Measure semantic stack layouts with the default allocator.
    ///
    /// Generated parsers also provide this as an inherent `const fn`.
    fn value_sizes() -> value_sizes::Report
    where
        Self: value_sizes::Metadata,
    {
        <Self as value_sizes::Metadata>::VALUE_SIZES
    }

    /// Measure semantic stack layouts with the allocator type used by `new_in`.
    /// No allocator or parser instance is constructed.
    fn value_sizes_in<A: alloc::alloc::Allocator + Copy>() -> value_sizes::Report
    where
        Self: value_sizes::Metadata<A>,
    {
        <Self as value_sizes::Metadata<A>>::VALUE_SIZES
    }

    /// Whether the grammar uses the `error` recovery symbol.
    ///
    /// When false, DFS can omit recovery even if conflicts require
    /// backtracking. A `%error` declaration alone sets the action error
    /// type and does not enable recovery.
    const ERROR_USED: bool;
    /// Whether a final action cell can contain a shift and a reduction or
    /// multiple reductions. This includes error and EOF lookaheads.
    ///
    /// Set this to false only when every cell has at most one action. DFS
    /// can then omit checkpoint handling even when a reduction can fail.
    const HAS_CONFLICTS: bool = true;
    /// Compatibility with previously generated parsers that require
    /// path validation for widened reductions. New parsers leave this off.
    #[doc(hidden)]
    const PLAN_REDUCTIONS: bool = false;
    /// Mark newly enabled reduction cells in the final table.
    #[doc(hidden)]
    fn plan_reduction(_state: usize, _class: usize) -> bool {
        Self::PLAN_REDUCTIONS
    }
    /// Whether any state in this parser's table is a compressed linear terminal-shift chain.
    const HAS_CHAINS: bool = true;
    /// Whether terminal shifts carry verified pattern reductions.
    const HAS_TERMINAL_FOLDS: bool = false;

    /// The type of terminal symbols.
    type Term: 'static;
    /// The type of terminal classes.
    type TermClass: terminalclass::TerminalClass<Term = Self::Term> + 'static;
    /// The type of non-terminal symbols.
    type NonTerm: nonterminal::NonTerminal + 'static;
    /// The compact integer type used for state indices.
    type StateIndex: table::Index + 'static;
    /// The reduce-rule container for a terminal action.
    type ReduceRules: table::ReduceRules + 'static;
    /// The type of the parser table.
    type Tables: table::ParserTables<
            TermClass = Self::TermClass,
            NonTerm = Self::NonTerm,
            StateIndex = Self::StateIndex,
            ReduceRules = Self::ReduceRules,
        > + 'static;

    /// Batch-only reduction cells encode the packed column offset in
    /// place of the LHS. A guarded reduction in a wide table is zero here
    /// and remains available in DIRECT for validation.
    #[doc(hidden)]
    const BATCH_ACTIONS: &'static [u32] = &[];
    #[doc(hidden)]
    const CONTINUATIONS: &'static [u64] = &[];

    /// Wide tables can place displaced columns within the same ten-bit index.
    #[doc(hidden)]
    const XOR_CONTINUATIONS: bool = false;

    /// Index a fixed-lookahead continuation by predecessor plus displacement.
    /// The reduction word then carries an 8-bit rule and a 6-bit length.
    #[doc(hidden)]
    const CLASS_CONTINUATIONS: bool = false;

    /// Optional dense tables of forced actions. A zero cell can also denote
    /// a conflict or compressed chain, which must use the general tables.
    #[doc(hidden)]
    const DIRECT: Option<table::DirectTables> = None;

    /// Return a state's unique reduction only for lookaheads that enable it.
    /// Other cells use the ordinary terminal action table.
    #[inline]
    fn default_reduction(_state: usize, _class: Self::TermClass) -> Option<usize> {
        None
    }

    /// Get the read-only tables shared by all contexts of this parser.
    ///
    /// Generated parsers return static data without allocating or decoding
    /// tables on first use. Context stacks and semantic values can still allocate.
    fn get_tables() -> &'static Self::Tables;

    /// Gets the `rusty_lr_parser` version that emitted this parser.
    #[doc(hidden)]
    fn __rusty_lr_parser_version() -> (usize, usize, usize) {
        (0, 0, 0)
    }

    /// Gets the `rustylr` version compatible with the generator that emitted this parser.
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (0, 0, 0)
    }

    /// Gets the `rusty_lr` version targeted by this generated parser.
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (0, 0, 0)
    }

    /// Asserts that this generated parser is compatible with the current runtime.
    #[doc(hidden)]
    fn __assert_rusty_lr_parser_version_compatible() {
        __assert_rusty_lr_parser_version_compatible(
            Self::__rusty_lr_parser_version(),
            Self::__rustylr_version(),
            Self::__rusty_lr_version(),
        );
    }
}

#[cfg(test)]
mod tests {
    use alloc::string::{String, ToString};

    fn assert_compatible(
        emitted_parser: (usize, usize, usize),
        emitted_rustylr: (usize, usize, usize),
        emitted_rusty_lr: (usize, usize, usize),
    ) {
        super::__assert_rusty_lr_parser_version_compatible(
            emitted_parser,
            emitted_rustylr,
            emitted_rusty_lr,
        );
    }

    fn panic_message(
        emitted_parser: (usize, usize, usize),
        emitted_rustylr: (usize, usize, usize),
        emitted_rusty_lr: (usize, usize, usize),
    ) -> String {
        let result = std::panic::catch_unwind(|| {
            assert_compatible(emitted_parser, emitted_rustylr, emitted_rusty_lr)
        });
        let payload = result.expect_err("version check should panic");
        if let Some(message) = payload.downcast_ref::<String>() {
            message.clone()
        } else if let Some(message) = payload.downcast_ref::<&'static str>() {
            message.to_string()
        } else {
            panic!("unexpected panic payload type");
        }
    }

    #[test]
    fn parser_version_check_compatible_versions() {
        let expected = super::__expected_rusty_lr_parser_version();
        let (major, minor, patch) = expected;
        assert_compatible(
            expected,
            crate::versions::COMPATIBLE_RUSTYLR_VERSION,
            crate::versions::COMPATIBLE_RUSTYLR_VERSION,
        );
        assert_compatible(
            (major, minor, patch + 1),
            crate::versions::COMPATIBLE_RUSTYLR_VERSION,
            crate::versions::COMPATIBLE_RUSTYLR_VERSION,
        );
        assert_compatible(expected, (0, 0, 0), (0, 0, 0));
    }

    #[test]
    fn parser_version_check_rejects_mismatch_and_formats_diagnostics() {
        let (major, minor, patch) = super::__expected_rusty_lr_parser_version();

        let major_msg = panic_message(
            (major + 1, minor, patch),
            crate::versions::COMPATIBLE_RUSTYLR_VERSION,
            crate::versions::COMPATIBLE_RUSTYLR_VERSION,
        );
        assert!(major_msg.contains("Version compatibility is not satisfied"));
        assert!(major_msg.contains("targeting rusty_lr"));

        let minor_msg = panic_message((major, minor + 1, patch), (1, 33, 0), (4, 2, 0));
        assert!(minor_msg.contains("emitted by rustylr 1.33.0"));
        assert!(minor_msg.contains("targeting rusty_lr 4.2.0"));
        assert!(minor_msg.contains("Use rusty_lr 4.2.x"));
        assert!(minor_msg.contains("re-emit the parser with rustylr"));

        let missing_parser = panic_message((0, 0, 0), (0, 0, 0), (0, 0, 0));
        assert!(missing_parser.contains("does not report a compatible generator version"));
        assert!(missing_parser.contains("re-emit the parser with rustylr"));

        let missing_public = panic_message((major, minor + 1, patch), (0, 0, 0), (0, 0, 0));
        assert!(missing_public.contains("incompatible rustylr version"));
        assert!(missing_public.contains("Use rusty_lr"));
    }
}
