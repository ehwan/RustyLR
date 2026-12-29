use proc_macro2::TokenTree;

/// Classify the next token for diagnostics only. Expansion still visits all
/// groups, including macros that deliberately use RustyLR substitutions.
#[derive(Clone, Copy, Default)]
pub(super) enum Prefix {
    #[default]
    Ordinary,
    Bang,
    OpaqueGroup,
    Location,
}

impl Prefix {
    pub fn advance(&mut self, token: &TokenTree) -> Self {
        let previous = *self;
        *self = match token {
            TokenTree::Punct(p) => match p.as_char() {
                '!' => Self::Bang,
                '#' | '$' => Self::OpaqueGroup,
                '@' => Self::Location,
                _ => Self::Ordinary,
            },
            // macro_rules! name { ... }
            TokenTree::Ident(_) if matches!(previous, Self::Bang) => Self::OpaqueGroup,
            _ => Self::Ordinary,
        };
        previous
    }
}

/// Only suggest a unique one-edit correction. Provider keys distinguish
/// terminals and nonterminals, but substitutions share a single namespace.
pub(super) fn correction<'a>(
    name: &str,
    keys: impl Iterator<Item = &'a String>,
    stack: &[String],
) -> Option<&'a str> {
    if name == "crate" || name.chars().count() < 3 {
        return None;
    }
    let chars: Vec<_> = name.chars().collect();
    let mut candidate = None;
    for key in keys.map(String::as_str).chain(["error"]) {
        let spelling = key.split_once(':').map_or(key, |(_, symbol)| symbol);
        if Some(spelling) == candidate || spelling.chars().count().abs_diff(chars.len()) > 1 {
            continue;
        }
        if one_edit(&chars, &spelling.chars().collect::<Vec<_>>()) {
            if candidate.is_some() {
                return None;
            }
            candidate = Some(spelling);
        }
    }
    // A back edge would turn the proposed correction into a cycle.
    // The input token type also cannot depend on the context allocator.
    let candidate = candidate?;
    let provider = if candidate == "error" {
        "errortype"
    } else {
        candidate
    };
    if stack.iter().any(|key| {
        key.split_once(':')
            .map_or(key.as_str(), |(_, symbol)| symbol)
            == provider
    }) || (provider == "allocator" && stack.first().is_some_and(|root| root == "tokentype"))
    {
        return None;
    }
    Some(candidate)
}

// Compare Unicode scalar values so a single edit can span several UTF-8 bytes.
fn one_edit(left: &[char], right: &[char]) -> bool {
    let common = left.iter().zip(right).take_while(|(a, b)| a == b).count();
    match (&left[common..], &right[common..]) {
        ([a, b, rest @ ..], [c, d, tail @ ..]) if a == d && b == c && rest == tail => true,
        ([_, rest @ ..], [_, tail @ ..]) if rest == tail => true,
        ([_, rest @ ..], tail) if rest == tail => true,
        (rest, [_, tail @ ..]) => rest == tail,
        _ => false,
    }
}
