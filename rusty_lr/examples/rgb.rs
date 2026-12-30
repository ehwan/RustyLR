use rusty_lr::parser::{Report, SpannedError};
use std::ops::Range;
use std::process::ExitCode;

rusty_lr::lr1! {
    %tokentype char;
    %start Color;
    %location Range<usize>;
    %error SpannedError<&'static str>;

    Color([u8; 3]): "rgb(" r=Channel ',' Gap g=Channel ',' Gap b=Channel ')' { [r,g,b] };
    Gap: ' '*;
    Channel(u8): digits=['0'-'9']+ {
        digits.into_iter().collect::<String>().parse::<u8>()
            .map_err(|_| SpannedError::new(@$.clone(), "RGB channel out of range"))?
    };
}

fn main() -> ExitCode {
    let Some(input) = std::env::args().nth(1) else {
        eprintln!("Pass an RGB value such as 'rgb(255, 128, 32)'");
        return ExitCode::FAILURE;
    };
    let tokens = input.char_indices().map(|(i, c)| (c, i..i + c.len_utf8()));
    let mut context = ColorContext::new(());
    let error = match context.parse_with_locations(tokens) {
        Ok((rgb, ())) => {
            println!("{rgb:?}");
            return ExitCode::SUCCESS;
        }
        Err(error) => error,
    };
    if let Some(action) = error.action_errors().next() {
        let report = action
            .with_source("input", &input)
            .with_label("expected a value from 0 to 255");
        eprintln!("{report}");
    } else if let Some(span) = error.location() {
        let problem = SpannedError::new(span.clone(), Report(&error));
        eprintln!("{}", problem.with_source("input", &input));
    } else {
        eprintln!("{}", Report(&error));
    }
    ExitCode::FAILURE
}
