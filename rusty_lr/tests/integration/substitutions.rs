#![deny(deprecated)]

rusty_lr::lr1! {
    %tokentype char;
    %start Word;
    Word(char): 'a' {
        macro_rules! first {
            ($tokentpye:expr $(, $Wrod:expr)*) => {{
                let _ = $crate::substitutions::FLAG;
                $(let _ = $Wrod;)*
                $tokentpye
            }};
        }
        macro_rules! ignore { ($($tt:tt)*) => {} }
        ignore!($tokentpye $Wrod);
        first!($1, 'b')
    };
}

const FLAG: () = ();

#[test]
fn macro_metavariables_survive_substitution() {
    let mut ctx = WordContext::with_default_userdata();
    assert_eq!(ctx.parse("a").unwrap().0, 'a');
}
