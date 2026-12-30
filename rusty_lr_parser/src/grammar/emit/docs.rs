//! Rustdoc for the public aliases, shared by all generation paths.

use proc_macro2::{Delimiter, TokenStream, TokenTree};

use super::Grammar;

// A type can contain arbitrary macro input, including Markdown and backticks.
// Keep it on one line even when the CLI prints the attribute as /// comments.
fn code(text: &str) -> String {
    let text = text.replace('\n', "\\n").replace('\r', "\\r");
    let longest = text.split(|c| c != '`').map(str::len).max().unwrap_or(0);
    let fence = "`".repeat(longest + 1);
    format!("{fence}{text}{fence}")
}

// Compact paths and generics without rewriting literal contents or identifiers
// that happen to contain the generated allocator name.
pub(in crate::grammar) fn type_name(tokens: &TokenStream) -> String {
    let mut name = String::new();
    for token in tokens.clone() {
        match token {
            TokenTree::Group(group) => {
                let (open, close) = match group.delimiter() {
                    Delimiter::Parenthesis => ("(", ")"),
                    Delimiter::Bracket => ("[", "]"),
                    Delimiter::Brace => ("{", "}"),
                    Delimiter::None => ("", ""),
                };
                name.push_str(open);
                name.push_str(&type_name(&group.stream()));
                name.push_str(close);
            }
            TokenTree::Punct(p) => {
                name.push(p.as_char());
                if matches!(p.as_char(), ',' | ';') {
                    name.push(' ');
                }
            }
            word => {
                if name.ends_with(|c: char| c.is_alphanumeric() || c == '_') {
                    name.push(' ');
                }
                if matches!(&word, TokenTree::Ident(id) if id == "__RustyLRAllocator") {
                    name.push_str("$allocator");
                } else {
                    name.push_str(&word.to_string());
                }
            }
        }
    }
    name.truncate(name.trim_end().len());
    name
}

impl Grammar {
    pub(super) fn context_doc(&self, start: &str) -> String {
        let (ty, _) = self
            .nonterminal_type(start)
            .expect("validated start symbol");
        let result = ty.map(type_name).unwrap_or_else(|| "()".into());
        let token = code(&type_name(&self.token_typename));
        let data = type_name(&self.userdata_typename);
        let location = code(&type_name(&self.location_typename));
        let input = if self.is_char {
            " or a `&str`"
        } else if self.is_u8 {
            ", a `&[u8]` or a `&str` (UTF-8 bytes)"
        } else {
            ""
        };
        let argument = if data == "()" { "()" } else { "data" };
        let result = code(&result);
        let data = code(&data);
        format!(
            "Parse `{start}` from an iterator of {token} tokens{input}.\n\n\
             `{start}Context::new({argument}).parse(input)` returns the first successful \
             `(value, userdata)` pair or a [`ParseError`]. Use `parse_all` for all results.\n\n\
             - **Value** {result}\n\
             - **User data** {data}\n\
             - **Location** {location}. Use `parse_with_locations` to supply `(token, location)` pairs.\n\n\
             `new` uses `Global`. If the user data implements `Default`, `default()` also works. \
             `new_in({argument}, allocator)` selects the grammar's `$allocator` type. \
             Use `try_new` or `try_new_in` to handle allocation failures."
        )
    }

    pub(super) fn syntax_error_doc(&self) -> String {
        let data = code(&type_name(&self.userdata_typename));
        let error = code(&type_name(&self.error_typename));
        let token = code(&type_name(&self.token_typename));
        let location = code(&type_name(&self.location_typename));
        format!(
            "Diagnostics carried by `Failure::Syntax` in [`ParseError`].\n\n\
             At a failing position, `term()` identifies the {token} token or EOF. \
             `location()` borrows the location of type {location}. \
             `expected_token_str()` lists expected terminal classes when available.\n\n\
             `action_errors()` borrows rejections of type {error}. \
             Each entry in `branch_errors` owns user data of type {data}. \
             Branch storage uses the context allocator."
        )
    }
}
