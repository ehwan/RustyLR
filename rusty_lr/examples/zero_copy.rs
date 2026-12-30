use std::ops::Range;

rusty_lr::lr1! {
    %tokentype char;
    %location std::ops::Range<usize>;
    %start Assignment;

    Assignment(($location, $location))
        : key=['a'-'z' '_']+! Gap '=' Gap '"' value=[^'"']*! '"' { (@key, @value) }
        ;
    Gap: ' '*!;
}

struct Assignment<'src> {
    key: &'src str,
    value: &'src str,
}

fn located(chunk: &str, base: usize) -> impl Iterator<Item = (char, Range<usize>)> {
    chunk.char_indices().map(move |(i, ch)| {
        let start = base + i;
        (ch, start..start + ch.len_utf8())
    })
}

fn parse_assignment(source: &str) -> Result<Assignment<'_>, ParseError> {
    let mut context = AssignmentContext::new(());
    let ((key, value), ()) = context.parse_with_locations(located(source, 0))?;
    // Both ranges come from UTF-8 boundaries in this same source.
    Ok(Assignment {
        key: &source[key],
        value: &source[value],
    })
}

fn main() -> Result<(), ParseError> {
    let source = r#"title = "café 🦀""#;
    let assignment = parse_assignment(source)?;
    println!("{} = {}", assignment.key, assignment.value);
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn both_fields_borrow_the_callers_buffer() {
        let source = String::from(r#"title = "café 🦀""#);
        let assignment = parse_assignment(&source).unwrap();
        assert!(std::ptr::eq(assignment.key, &source[..5]));
        assert!(std::ptr::eq(assignment.value, &source[9..source.len() - 1]));
        assert_eq!(assignment.value, "café 🦀");
    }

    #[test]
    fn empty_value_starts_just_after_the_opening_quote() {
        let source = r#"key="""#;
        let assignment = parse_assignment(source).unwrap();
        assert!(std::ptr::eq(assignment.value, &source[5..5]));
    }

    #[test]
    fn unterminated_value_reports_eof_in_bytes() {
        let source = r#"key="🦀"#;
        let Err(error) = parse_assignment(source) else {
            panic!("expected a missing closing quote");
        };
        assert_eq!(error.location(), Some(&(source.len()..source.len())));
    }

    // The filename grammar in the README can split at either dot.
    rusty_lr::lr1! {
        %tokentype char;
        %location std::ops::Range<usize>;
        %start Name;
        %allow shift_reduce_conflict('.');

        Name(($location, $location))
            : stem=.+! '.' suffix=.+! { (@stem, @suffix) }
            ;
    }

    #[test]
    fn replay_keeps_absolute_ranges_across_chunks() {
        let source = "한.🦀.gz";
        for cut in source.char_indices().map(|(i, _)| i).chain([source.len()]) {
            let (prefix, suffix) = source.split_at(cut);
            let mut context = NameContext::new(());
            context
                .feed_many_with_locations(located(prefix, 0))
                .unwrap();
            let results = context
                .parse_all_with_locations(located(suffix, cut))
                .unwrap();
            let names: Vec<_> = results
                .map(|result| {
                    let ((stem, suffix), ()) = result.unwrap();
                    (&source[stem], &source[suffix])
                })
                .collect();
            assert_eq!(names, [("한.🦀", "gz"), ("한", "🦀.gz")], "cut {cut}");
        }
    }
}
