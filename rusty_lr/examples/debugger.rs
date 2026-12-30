//! Stop at token boundaries in a live parser. Only the input string varies.

use std::io::{self, BufRead, Write};
use std::process::ExitCode;

rusty_lr::lr1! {
    %tokentype char;
    %userdata &'static str;
    %error &'static str;
    %start Entry;
    // Keep FirstDay and FirstMonth separate so the checkpoint is
    // visible between calls to feed, even for this tiny grammar.
    %optimize none;

    %allow reduce_reduce_conflict('/');
    Entry((u8, u8)): Date ';' { Date };
    Date((u8, u8))
        : d=FirstDay '/' m=Number { month_day(m, d)? }
        | m=FirstMonth '/' d=Number { month_day(m, d)? }
        ;
    FirstDay(u8): Number { *data = "day first"; Number };
    FirstMonth(u8): Number { *data = "month first"; Number };
    Number(u8): a=Digit b=Digit { 10 * a + b };
    Digit(u8): d=['0'-'9'] { d as u8 - b'0' };
}

fn month_day(month: u8, day: u8) -> Result<(u8, u8), &'static str> {
    let days = match month {
        2 => 29,
        4 | 6 | 9 | 11 => 30,
        1..=12 => 31,
        _ => return Err("invalid month"),
    };
    if !(1..=days).contains(&day) {
        return Err("invalid day");
    }
    Ok((month, day))
}

fn main() -> io::Result<ExitCode> {
    let input = std::env::args().nth(1).unwrap_or_else(|| "04/23;".into());
    inspect(&input, io::stdin().lock(), io::stdout().lock())
}

fn inspect(input: &str, commands: impl BufRead, mut out: impl Write) -> io::Result<ExitCode> {
    let mut context = EntryContext::new("undecided");
    let mut commands = commands.lines();
    let mut running = false;
    writeln!(
        out,
        "step (Enter) | run to checkpoint count change, blocked token or EOF | quit"
    )?;

    // Each iteration offers exactly one lookahead, including EOF. Queries
    // can see checkpoint alternatives but cannot predict action errors.
    let mut tokens = input.chars();
    let mut index = 0;
    loop {
        let next = tokens.next();
        let viable = match next {
            Some(token) => context.can_feed(&token),
            None => context.can_accept(),
        };
        let checkpoints = context.checkpoint_count();
        if !running || !viable || next.is_none() {
            let label = next.map_or_else(|| "EOF".into(), |token| format!("{token:?}"));
            writeln!(out, "token {index} {label} | grammar allows: {viable}")?;
            let (expected, _) = context.expected_token_str();
            writeln!(
                out,
                "  expected: {}",
                expected.collect::<Vec<_>>().join(", ")
            )?;
            let stack = context.state_stack().collect::<Vec<_>>();
            writeln!(out, "  states (top first): {stack:?}")?;
            writeln!(
                out,
                "  checkpoints: {checkpoints} | active data: {:?}",
                context.userdata()
            )?;
            running = loop {
                write!(out, "> ")?;
                out.flush()?;
                let Some(line) = commands.next().transpose()? else {
                    return Ok(ExitCode::SUCCESS);
                };
                match line.trim() {
                    "step" | "" => break false,
                    "run" => break true,
                    "quit" => return Ok(ExitCode::SUCCESS),
                    _ => writeln!(out, "Use step, run or quit.")?,
                }
            };
        }

        let Some(token) = next else {
            return match context.accept() {
                Ok((value, data)) => {
                    writeln!(out, "accepted: {value:?} | data: {data:?}")?;
                    Ok(ExitCode::SUCCESS)
                }
                Err(error) => failed(error, out),
            };
        };
        if let Err(error) = context.feed(token) {
            return failed(error, out);
        }
        index += 1;
        // Only the counts at the two boundaries are observable.
        running &= context.checkpoint_count() == checkpoints;
    }
}

fn failed(error: ParseError, mut out: impl Write) -> io::Result<ExitCode> {
    // The context is consumed. Each diagnostic owns the data for its branch.
    writeln!(out, "{error}")?;
    if let Some(diagnostic) = error.as_syntax() {
        for branch in &diagnostic.branch_errors {
            writeln!(
                out,
                "  state {} | data: {:?} | {}",
                branch.state(),
                branch.userdata(),
                branch
                    .reduce_action_error()
                    .copied()
                    .unwrap_or("syntax error")
            )?;
        }
    }
    Ok(ExitCode::FAILURE)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn session(input: &str, commands: &str, expected: ExitCode) -> String {
        let mut output = Vec::new();
        let status = inspect(input, commands.as_bytes(), &mut output).unwrap();
        assert_eq!(status, expected);
        String::from_utf8(output).unwrap()
    }

    #[test]
    fn run_stops_at_a_live_checkpoint_then_at_eof() {
        let output = session("04/23;", "run\nrun\nstep\n", ExitCode::SUCCESS);
        assert!(output.contains("token 3 '2'"));
        assert!(output.contains(r#"checkpoints: 1 | active data: "day first""#));
        assert!(output.contains("token 6 EOF | grammar allows: true"));
        assert!(output.contains(r#"checkpoints: 0 | active data: "month first""#));
        assert!(output.contains(r#"accepted: (4, 23) | data: "month first""#));
    }

    #[test]
    fn accept_takes_the_first_result_with_an_alternative_pending() {
        let output = session("04/05;", "run\nrun\n\n", ExitCode::SUCCESS);
        let (_, eof) = output.split_once("token 6 EOF").unwrap();
        assert!(eof.contains(r#"checkpoints: 1 | active data: "day first""#));
        assert!(eof.contains(r#"accepted: (5, 4) | data: "day first""#));
    }

    #[test]
    fn grammatical_lookahead_can_still_fail_on_both_branches() {
        let output = session("04/31;", "run\nstep\n\nstep\n", ExitCode::FAILURE);
        assert!(output.contains("token 5 ';' | grammar allows: true"));
        assert!(output.contains("expected: ';'"));
        assert!(output.contains(r#"data: "day first" | invalid month"#));
        assert!(output.contains(r#"data: "month first" | invalid day"#));
    }

    #[test]
    fn run_pauses_before_a_blocked_token_or_premature_eof() {
        for (input, lookahead) in [("04/2λ;", "4 'λ'"), ("04/23", "5 EOF")] {
            let output = session(input, "run\nrun\nstep\n", ExitCode::FAILURE);
            assert!(output.contains(&format!("token {lookahead} | grammar allows: false")));
            assert!(output.contains(r#"data: "day first" | syntax error"#));
            assert!(output.contains(r#"data: "month first" | syntax error"#));
        }
    }

    #[test]
    fn only_step_and_run_advance_the_parser() {
        for commands in ["unknown\nquit\nrun\n", ""] {
            let output = session("?", commands, ExitCode::SUCCESS);
            assert!(output.contains("token 0 '?'"));
            assert_eq!(
                output.contains("Use step, run or quit."),
                !commands.is_empty()
            );
            assert!(!output.contains("syntax error"));
        }
    }
}
