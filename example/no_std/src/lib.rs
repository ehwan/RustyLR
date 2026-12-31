//! Generate one parser in build.rs and another with a procedural macro.
//! Both run with the allocator supplied by the final application.
#![no_std]

extern crate alloc;

pub mod readings {
    include!(concat!(env!("OUT_DIR"), "/readings.rs"));
}

pub mod expression {
    rusty_lr::lr1! {
        %tokentype char;
        %start Expr;
        %allow shift_reduce_conflict('-');

        Expr(i32)
            : left=Expr '-' right=Expr { left - right }
            | digit=['0'-'9'] { digit.to_digit(10).unwrap() as i32 }
            ;
    }
}

#[cfg(test)]
mod tests {
    use super::{expression::ExprContext, readings::ReadingsContext};

    #[test]
    fn build_script_and_macro_share_the_runtime_layout_report() {
        use rusty_lr::parser::value_sizes::{Metadata, Report};

        fn report<P: Metadata>() -> Report {
            P::value_sizes()
        }

        const EXPR: Report = super::expression::Parser::value_sizes();
        let from_macro = report::<super::expression::Parser>();
        let from_build = report::<super::readings::Parser>();
        assert_eq!(EXPR.slot, from_macro.slot);
        assert_eq!(from_macro.slot.size(), size_of::<super::expression::Data>());
        assert_eq!(from_build.slot.size(), size_of::<super::readings::Data>());
        assert!(from_build.variants.iter().any(|v| v.is_boxed));
    }

    #[test]
    fn recover_and_reuse_the_context() {
        let mut ctx = ReadingsContext::new(());
        let (values, _) = ctx.parse(b"1;?;9;").unwrap();
        assert_eq!(values, [Some(1), None, Some(9)]);
        ctx.reset(());
        assert_eq!(ctx.parse(b"3;").unwrap().0, [Some(3)]);
    }

    #[test]
    fn enumerate_both_groupings() {
        let mut ctx = ExprContext::new(());
        let results = ctx.parse_all("7-3-1").unwrap().map(Result::unwrap);
        let values: alloc::vec::Vec<_> = results.map(|(value, _)| value).collect();
        assert_eq!(values, [3, 5]);
    }
}
