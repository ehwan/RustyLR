//! Target layouts of a generated parser's semantic stack and payloads.

use super::Parser;
use alloc::alloc::{Allocator, Global};
use alloc::boxed::Box;
use core::alloc::Layout;
use core::fmt;

/// One payload variant shared by the listed symbols. Layouts exclude heap contents.
#[derive(Clone, Copy, Debug)]
pub struct Variant {
    /// Grammar symbols or patterns sharing this variant.
    pub symbols: &'static [&'static str],
    /// Payload type before the grammar's `box` modifier. A repetition
    /// reports `Count` when the target uses a counter in place of a vector.
    pub ty: &'static str,
    /// Whether the grammar applies `box` to this group.
    pub is_boxed: bool,
    /// Payload layout without the modifier.
    pub inline: Layout,
    /// Layout of the box handle with the selected allocator.
    pub with_box: Layout,
}

impl Variant {
    #[doc(hidden)]
    pub const fn new<T, A: Allocator>(
        symbols: &'static [&'static str],
        ty: &'static str,
        is_boxed: bool,
    ) -> Self {
        Self {
            symbols,
            ty,
            is_boxed,
            inline: Layout::new::<T>(),
            with_box: Layout::new::<Box<T, A>>(),
        }
    }

    /// Current payload layout, excluding the enum's tag and padding.
    pub const fn stored(&self) -> Layout {
        if self.is_boxed {
            self.with_box
        } else {
            self.inline
        }
    }
}

/// Layouts measured on the compilation target for one allocator type.
///
/// [Display](fmt::Display) lists payloads from largest to smallest by stored size.
/// The report excludes heap contents and the state and location stacks.
#[derive(Clone, Copy, Debug)]
pub struct Report {
    /// One element of the ordinary semantic value stack, including padding.
    pub slot: Layout,
    /// Whether the parser also has code for separate typed columns.
    pub typed_stack: bool,
    /// One entry per payload variant, in generated enum order.
    pub variants: &'static [Variant],
}

/// Layout metadata for a generated parser with context allocator `A`.
///
/// This separate bound lets older generated parsers and hand-written tables
/// continue implementing [`Parser`] without supplying fictitious layouts.
pub trait Metadata<A: Allocator + Copy = Global>: Parser {
    /// The same target layouts returned by [`Parser::value_sizes_in`].
    const VALUE_SIZES: Report;
}

impl fmt::Display for Report {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(
            f,
            "Semantic value slot: {} bytes (alignment {})",
            self.slot.size(),
            self.slot.align()
        )?;
        if self.typed_stack {
            writeln!(
                f,
                "Some paths can store payloads in separate typed columns."
            )?;
        }
        write!(f, "  stored  align  inline     box  symbols (type)")?;
        // Scan once per distinct layout to keep formatting allocation-free
        // without a per-grammar array of scratch space.
        let key = |v: &Variant| (v.stored().size(), v.stored().align());
        let mut limit = None;
        while let Some(layout) = self
            .variants
            .iter()
            .map(key)
            .filter(|k| limit.is_none_or(|last| *k < last))
            .max()
        {
            for row in self.variants.iter().filter(|v| key(v) == layout) {
                write!(
                    f,
                    "\n{:8} {:6} {:7} {:7}  ",
                    layout.0,
                    layout.1,
                    row.inline.size(),
                    row.with_box.size()
                )?;
                for (i, symbol) in row.symbols.iter().enumerate() {
                    if i != 0 {
                        f.write_str(", ")?;
                    }
                    f.write_str(symbol)?;
                }
                write!(f, " ({}{})", if row.is_boxed { "box " } else { "" }, row.ty)?;
            }
            limit = Some(layout);
        }
        Ok(())
    }
}

// Keep the generated module to one row per final variant. The concrete
// accessors can be const even though the Parser trait methods cannot.
#[doc(hidden)]
#[macro_export]
macro_rules! __rusty_lr_value_sizes {
    (
        $parser:ident, $data:ident<$a:ident>,
        $(($ty:ty, $name:expr, $boxed:literal, $symbols:expr)),* $(,)?
    ) => {
        #[allow(unused_braces, unused_parens)]
        impl<$a: $crate::__prelude::Allocator + Copy>
            $crate::parser::value_sizes::Metadata<$a> for $parser
        {
            const VALUE_SIZES: $crate::parser::value_sizes::Report =
                $crate::parser::value_sizes::Report {
                    slot: ::core::alloc::Layout::new::<$data<$a>>(),
                    typed_stack: <$data<$a> as
                        $crate::parser::semantic_value::SemanticValue>::TYPED_STACK,
                    variants: &[$(
                        $crate::parser::value_sizes::Variant::new::<$ty, $a>($symbols, $name, $boxed)
                    ),*],
                };
        }

        #[allow(dead_code)]
        impl $parser {
            /// Measure semantic values with the default allocator on this target.
            pub const fn value_sizes() -> $crate::parser::value_sizes::Report {
                <Self as $crate::parser::value_sizes::Metadata>::VALUE_SIZES
            }

            /// Measure semantic values for the allocator type used with `new_in`.
            pub const fn value_sizes_in<$a: $crate::__prelude::Allocator + Copy>()
                -> $crate::parser::value_sizes::Report
            {
                <Self as $crate::parser::value_sizes::Metadata<$a>>::VALUE_SIZES
            }
        }
    };
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::string::ToString;

    #[test]
    fn display_groups_equal_layouts_and_includes_zero_sized_values() {
        #[repr(align(8))]
        struct Aligned;

        const REPORT: Report = Report {
            slot: Layout::new::<(Aligned, [u8; 2])>(),
            typed_stack: false,
            variants: &[
                Variant::new::<(), Global>(&["Empty"], "()", false),
                Variant::new::<[u8; 2], Global>(&["First"], "[u8; 2]", false),
                Variant::new::<Aligned, Global>(&["Aligned"], "Aligned", false),
                Variant::new::<[i8; 2], Global>(&["Second"], "[i8; 2]", false),
            ],
        };
        let output = REPORT.to_string();
        let mut rows = output.lines().skip(2);
        for name in ["First", "Second", "Aligned", "Empty"] {
            assert!(rows.next().unwrap().contains(name));
        }
        assert!(rows.next().is_none());
    }
}
