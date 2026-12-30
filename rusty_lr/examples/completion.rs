//! Complete a travel query at the end of the supplied text.

use rusty_lr::parser::Report;
use rusty_lr::parser::terminalclass::TerminalClass;
use std::process::ExitCode;

// Keep this small vocabulary in sync with the %token patterns below.
const WORDS: &[&str] = &[
    "paris", "vienna", "oslo", "dijon", "to", "nonstop", "sleeper",
];

rusty_lr::lr1! {
    // RustyLR matches tokens by reference, so each pattern matches &&str.
    %tokentype &'static str;
    %token hub &"paris" | &"vienna";
    %token airport &"oslo";
    %token station &"dijon";
    %token to &"to";
    %token nonstop &"nonstop";
    %token sleeper &"sleeper";
    %start Trip;
    %error &'static str;

    // On lookahead "to", keep both readings of the origin "paris".
    %allow reduce_reduce_conflict(to);
    Trip(&'static str): Flight nonstop? { "flight" } | NightTrain sleeper { "night train" };
    Flight: from=Airport to dest=Airport { check_route(from, dest)?; };
    NightTrain: from=Station to dest=Station { check_route(from, dest)?; };
    Airport(&'static str): [hub airport];
    Station(&'static str): [hub station];
}

fn check_route(from: &str, dest: &str) -> Result<(), &'static str> {
    #[cfg(test)]
    tests::CHECKS.set(tests::CHECKS.get() + 1);
    if from == dest {
        return Err("choose a different destination");
    }
    Ok(())
}

fn suggestions(context: &TripContext, fragment: &str) -> Vec<&'static str> {
    if !fragment.is_empty() {
        // Probe only the words that match the unfinished token.
        return WORDS
            .iter()
            .copied()
            .filter(|word| word.starts_with(fragment) && context.can_feed(word))
            .collect();
    }

    // At a word boundary, expand all expected terminal classes in one query.
    let (classes, _) = context.expected_token();
    let mut words: Vec<_> = WORDS
        .iter()
        .copied()
        .filter(|word| classes.contains(&TerminalClasses::from_term(word)))
        .collect();
    if classes.contains(&TerminalClasses::EOF) {
        words.push("<end>");
    }
    words
}

fn complete(input: &str) -> Result<Vec<&'static str>, String> {
    let (prefix, fragment) = input
        .rsplit_once(char::is_whitespace)
        .unwrap_or(("", input));
    let mut context = TripContext::new(());
    for word in prefix.split_whitespace() {
        let token = WORDS
            .iter()
            .find(|&&w| w == word)
            .ok_or_else(|| format!("Unknown word {word:?}"))?;
        context
            .feed(*token)
            .map_err(|error| Report(&error).to_string())?;
    }
    Ok(suggestions(&context, fragment))
}

fn main() -> ExitCode {
    let input = std::env::args().skip(1).collect::<Vec<_>>().join(" ");
    match complete(&input) {
        Ok(words) if words.is_empty() => println!("No matches"),
        Ok(words) => println!("{}", words.join(" ")),
        Err(error) => {
            eprintln!("{error}");
            return ExitCode::FAILURE;
        }
    }
    ExitCode::SUCCESS
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::Cell;

    thread_local! {
        pub(super) static CHECKS: Cell<usize> = const { Cell::new(0) };
    }

    #[test]
    fn only_whitespace_commits_a_word() {
        assert_eq!(complete("pa").unwrap(), ["paris"]);
        assert_eq!(complete("paris").unwrap(), ["paris"]);
        assert_eq!(complete("paris ").unwrap(), ["to"]);
        assert_eq!(complete("paris  to\tv").unwrap(), ["vienna"]);
        assert!(complete("paris to s").unwrap().is_empty());
        assert!(complete("paris via ").is_err());
        assert!(complete("paris nonstop ").is_err());
    }

    #[test]
    fn both_routes_contribute_until_a_city_rules_one_out() {
        assert_eq!(
            complete("paris to ").unwrap(),
            ["paris", "vienna", "oslo", "dijon"]
        );
        assert_eq!(complete("paris to oslo ").unwrap(), ["nonstop", "<end>"]);
        assert_eq!(complete("paris to dijon ").unwrap(), ["sleeper"]);
        assert_eq!(complete("paris to vienna sleeper ").unwrap(), ["<end>"]);
    }

    #[test]
    fn boundary_suggestions_agree_with_individual_probes() {
        for prefix in [
            "",
            "paris",
            "paris to",
            "paris to vienna",
            "paris to oslo",
            "paris to dijon",
            "paris to vienna sleeper",
        ] {
            let mut context = TripContext::new(());
            context.feed_many(prefix.split_whitespace()).unwrap();
            let words = suggestions(&context, "");
            for word in WORDS {
                assert_eq!(
                    words.contains(word),
                    context.can_feed(word),
                    "{prefix} {word}"
                );
            }
            assert_eq!(words.contains(&"<end>"), context.can_accept(), "{prefix}");
        }
    }

    #[test]
    fn queries_leave_both_branches_available() {
        for (tail, expected) in [
            ("", "flight"),
            ("nonstop", "flight"),
            ("sleeper", "night train"),
        ] {
            CHECKS.set(0);
            let mut context = TripContext::new(());
            context.feed_many(["paris", "to", "vienna"]).unwrap();
            assert!(context.checkpoint_count() > 0);
            assert_eq!(suggestions(&context, ""), ["nonstop", "sleeper", "<end>"]);
            assert_eq!(suggestions(&context, "s"), ["sleeper"]);
            assert_eq!(suggestions(&context, "n"), ["nonstop"]);
            assert!(context.can_accept());
            assert_eq!(CHECKS.get(), 0);
            assert_eq!(context.parse(tail.split_whitespace()).unwrap().0, expected);
            assert_eq!(CHECKS.get(), 1);
        }
    }

    #[test]
    fn syntax_can_suggest_a_route_that_an_action_rejects() {
        assert_eq!(
            complete("paris to paris ").unwrap(),
            ["nonstop", "sleeper", "<end>"]
        );
        let message = complete("paris to paris nonstop ").unwrap_err();
        assert!(message.contains("choose a different destination"));

        let mut context = TripContext::new(());
        context.feed_many(["paris", "to", "paris"]).unwrap();
        let error = context.accept().unwrap_err();
        assert!(
            error
                .action_errors()
                .any(|e| *e == "choose a different destination")
        );
    }
}
