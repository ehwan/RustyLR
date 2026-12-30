//! Offer punctuation edits for a short command in a line editor.
use rusty_lr::parser::nondeterministic::TokenEdit;

rusty_lr::lr1! {
    %tokentype char;
    %start Call;
    Call: Word '(' $sep(Word, ',') ')' ';';
    Word: ['a'-'z' 'α'-'ω']+;
}

fn main() -> Result<(), ParseError> {
    let input = std::env::args().nth(1).unwrap_or_else(|| "add(π,y;".into());
    for line in check(&input)? {
        println!("{line}");
    }
    Ok(())
}

fn check(input: &str) -> Result<Vec<String>, ParseError> {
    let mut context = CallContext::try_new(())?;
    let mut cursor = input.len();
    for (byte, token) in input.char_indices() {
        // Stop before a failed feed would consume the context.
        if !context.try_can_feed(&token)? {
            cursor = byte;
            break;
        }
        context.feed(token)?;
    }
    if cursor == input.len() && context.try_can_accept()? {
        context.accept()?;
        return Ok(vec!["Valid call".into()]);
    }

    let rest: Vec<_> = input[cursor..].chars().collect();
    let edits = context.try_cfg_repairs(&rest, &['(', ',', ')', ';'])?;
    if edits.is_empty() {
        return Ok(vec![format!(
            "No suggested edit at byte {cursor} completes the call"
        )]);
    }
    Ok(edits
        .into_iter()
        .map(|edit| match edit {
            TokenEdit::Insert(token) => format!("Insert {token:?} at byte {cursor}"),
            TokenEdit::Delete => {
                let end = cursor + rest[0].len_utf8();
                format!("Delete {:?} at bytes {cursor}..{end}", rest[0])
            }
        })
        .collect())
}

#[test]
fn offsets_are_utf8_bytes() {
    assert_eq!(check("add(π,y;").unwrap(), ["Insert ')' at byte 8"]);
    assert_eq!(check("add(π,,y);").unwrap(), ["Delete ',' at bytes 7..8"]);
    assert_eq!(check("add(π,y)").unwrap(), ["Insert ';' at byte 9"]);
    assert_eq!(
        check("add(π,y);界").unwrap(),
        ["Delete '界' at bytes 10..13"]
    );
}
