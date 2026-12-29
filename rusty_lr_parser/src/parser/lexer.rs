use proc_macro2::Delimiter;
use proc_macro2::Group;
use proc_macro2::Ident;
use proc_macro2::Punct;
use proc_macro2::TokenStream;
use proc_macro2::TokenTree;

use quote::ToTokens;
use quote::TokenStreamExt;

use super::location::Location;
use super::parser_expanded::GrammarContext;
use super::parser_expanded::ParseError;

#[allow(dead_code)]
#[derive(Clone, Debug)]
pub enum Lexed {
    Ident(Ident),
    Colon(Punct),
    Semicolon(Punct),
    Pipe(Punct),
    Percent(Punct),
    Equal(Punct),
    Plus(Punct),
    Star(Punct),
    Question(Punct),
    Caret(Punct),
    Minus(Punct),
    Exclamation(Punct),
    Dot(Punct),
    Dollar(Punct),
    Comma(Punct),
    OtherPunct(Punct),

    IntLiteral(syn::LitInt),
    ByteLiteral(syn::LitByte),
    ByteStrLiteral(syn::LitByteStr),
    CharLiteral(syn::LitChar),
    StrLiteral(syn::LitStr),
    OtherLiteral(syn::Lit),

    ParenGroup(Group),
    BraceGroup(Group),
    Bounds(Group, Result<super::args::Bounds, &'static str>),
    BracketGroup(Group),
    NoneGroup(Group),
    LParen,
    RParen,
    LBrace,
    RBrace,
    LBracket,
    RBracket,

    Left(Ident),         // %left
    Right(Ident),        // %right
    Token(Ident),        // %token
    Merge(Ident),        // %merge
    Start(Ident),        // %start
    TokenType(Ident),    // %tokentype
    UserData(Ident),     // %userdata
    ErrorType(Ident),    // %error
    ModulePrefix(Ident), // %moduleprefix
    Lalr(Ident),         // %lalr
    Prec(Ident),         // %prec
    Precedence(Ident),   // %precedence
    Optimize(Ident),     // %optimize
    DPrec(Ident),        // %dprec
    Location(Ident),     // %location
    Deny(Ident),
    Allow(Ident), // %allow
}
impl Lexed {
    pub fn append_to_stream(self, stream: &mut TokenStream) {
        match self {
            Lexed::Ident(ident) => stream.append(ident),
            Lexed::Colon(punct) => stream.append(punct),
            Lexed::Semicolon(punct) => stream.append(punct),
            Lexed::Pipe(punct) => stream.append(punct),
            Lexed::Percent(punct) => stream.append(punct),
            Lexed::Equal(punct) => stream.append(punct),
            Lexed::Plus(punct) => stream.append(punct),
            Lexed::Star(punct) => stream.append(punct),
            Lexed::Question(punct) => stream.append(punct),
            Lexed::Caret(punct) => stream.append(punct),
            Lexed::Minus(punct) => stream.append(punct),
            Lexed::Exclamation(punct) => stream.append(punct),
            Lexed::Dot(punct) => stream.append(punct),
            Lexed::Dollar(punct) => stream.append(punct),
            Lexed::Comma(punct) => stream.append(punct),
            Lexed::OtherPunct(punct) => stream.append(punct),

            Lexed::IntLiteral(i) => stream.extend(i.into_token_stream()),
            Lexed::ByteLiteral(b) => stream.extend(b.into_token_stream()),
            Lexed::ByteStrLiteral(bs) => stream.extend(bs.into_token_stream()),
            Lexed::CharLiteral(c) => stream.extend(c.into_token_stream()),
            Lexed::StrLiteral(s) => stream.extend(s.into_token_stream()),
            Lexed::OtherLiteral(l) => stream.extend(l.into_token_stream()),

            Lexed::ParenGroup(group) => stream.append(group),
            Lexed::BraceGroup(group) | Lexed::Bounds(group, _) => stream.append(group),
            Lexed::BracketGroup(group) => stream.append(group),
            Lexed::NoneGroup(group) => stream.append(group),

            Lexed::LParen => unreachable!("LParen::stream()"),
            Lexed::RParen => unreachable!("RParen::stream()"),
            Lexed::LBrace => unreachable!("LBrace::stream()"),
            Lexed::RBrace => unreachable!("RBrace::stream()"),
            Lexed::LBracket => unreachable!("LBracket::stream()"),
            Lexed::RBracket => unreachable!("RBracket::stream()"),

            Lexed::Left(ident) => {
                stream.append(ident);
            }
            Lexed::Right(ident) => {
                stream.append(ident);
            }
            Lexed::Token(ident) => {
                stream.append(ident);
            }
            Lexed::Start(ident) | Lexed::Merge(ident) => {
                stream.append(ident);
            }
            Lexed::TokenType(ident) => {
                stream.append(ident);
            }
            Lexed::UserData(ident) => {
                stream.append(ident);
            }
            Lexed::ErrorType(ident) => {
                stream.append(ident);
            }
            Lexed::ModulePrefix(ident) => {
                stream.append(ident);
            }
            Lexed::Lalr(ident) => {
                stream.append(ident);
            }
            Lexed::Prec(ident) => {
                stream.append(ident);
            }
            Lexed::Precedence(ident) => {
                stream.append(ident);
            }
            Lexed::Optimize(ident) => {
                stream.append(ident);
            }
            Lexed::DPrec(ident) => {
                stream.append(ident);
            }
            Lexed::Location(ident) => {
                stream.append(ident);
            }
            Lexed::Deny(ident) | Lexed::Allow(ident) => {
                stream.append(ident);
            }
        }
    }
}
impl std::fmt::Display for Lexed {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Lexed::Ident(_) => write!(f, "<Ident>"),
            Lexed::Colon(_) => write!(f, "':'"),
            Lexed::Semicolon(_) => write!(f, "';'"),
            Lexed::Pipe(_) => write!(f, "'|'"),
            Lexed::Percent(_) => write!(f, "'%'"),
            Lexed::IntLiteral(_) => write!(f, "<IntLiteral>"),
            Lexed::ByteLiteral(_) => write!(f, "<ByteLiteral>"),
            Lexed::ByteStrLiteral(_) => write!(f, "<ByteStrLiteral>"),
            Lexed::CharLiteral(_) => write!(f, "<CharLiteral>"),
            Lexed::StrLiteral(_) => write!(f, "<StrLiteral>"),
            Lexed::OtherLiteral(_) => write!(f, "<OtherLiteral>"),
            Lexed::Equal(_) => write!(f, "'='"),
            Lexed::Plus(_) => write!(f, "'+'"),
            Lexed::Star(_) => write!(f, "'*'"),
            Lexed::Question(_) => write!(f, "'?'"),
            Lexed::Caret(_) => write!(f, "'^'"),
            Lexed::Minus(_) => write!(f, "'-'"),
            Lexed::Exclamation(_) => write!(f, "'!'"),
            Lexed::Dot(_) => write!(f, "'.'"),
            Lexed::Dollar(_) => write!(f, "'$'"),
            Lexed::Comma(_) => write!(f, "','"),
            Lexed::OtherPunct(p) => write!(f, "'{}'", p.as_char()),

            Lexed::ParenGroup(_) => write!(f, "<ParenGroup>"),
            Lexed::BraceGroup(_) => write!(f, "<BraceGroup>"),
            Lexed::Bounds(group, _) => write!(f, "{group}"),
            Lexed::BracketGroup(_) => write!(f, "<BracketGroup>"),
            Lexed::NoneGroup(_) => write!(f, "<NoneGroup>"),
            Lexed::LParen => write!(f, "'('"),
            Lexed::RParen => write!(f, "')'"),
            Lexed::LBrace => write!(f, "'{{'"),
            Lexed::RBrace => write!(f, "'}}'"),
            Lexed::LBracket => write!(f, "'['"),
            Lexed::RBracket => write!(f, "'['"),

            Lexed::Left(_) => write!(f, "left"),
            Lexed::Right(_) => write!(f, "right"),
            Lexed::Token(_) => write!(f, "token"),
            Lexed::Merge(_) => write!(f, "merge"),
            Lexed::Start(_) => write!(f, "start"),
            Lexed::TokenType(_) => write!(f, "tokentype"),
            Lexed::UserData(_) => write!(f, "userdata"),
            Lexed::ErrorType(_) => write!(f, "error"),
            Lexed::ModulePrefix(_) => write!(f, "moduleprefix"),
            Lexed::Lalr(_) => write!(f, "lalr"),
            Lexed::Prec(_) => write!(f, "prec"),
            Lexed::Precedence(_) => write!(f, "precedence"),
            Lexed::Optimize(_) => write!(f, "optimize"),
            Lexed::DPrec(_) => write!(f, "dprec"),
            Lexed::Location(_) => write!(f, "location"),
            Lexed::Deny(_) => write!(f, "deny"),
            Lexed::Allow(_) => write!(f, "allow"),
        }
    }
}

fn ident_to_keyword(ident: Ident) -> Option<Lexed> {
    match ident.to_string().as_str() {
        "left" => Some(Lexed::Left(ident)),
        "right" => Some(Lexed::Right(ident)),
        "token" => Some(Lexed::Token(ident)),
        "merge" => Some(Lexed::Merge(ident)),
        "start" => Some(Lexed::Start(ident)),
        "tokentype" => Some(Lexed::TokenType(ident)),
        "userdata" => Some(Lexed::UserData(ident)),
        "error" => Some(Lexed::ErrorType(ident)),
        "moduleprefix" => Some(Lexed::ModulePrefix(ident)),
        "lalr" => Some(Lexed::Lalr(ident)),
        "prec" => Some(Lexed::Prec(ident)),
        "precedence" => Some(Lexed::Precedence(ident)),
        "optimize" => Some(Lexed::Optimize(ident)),
        "dprec" => Some(Lexed::DPrec(ident)),
        "location" => Some(Lexed::Location(ident)),
        "deny" => Some(Lexed::Deny(ident)),
        "allow" => Some(Lexed::Allow(ident)),
        _ => None,
    }
}

fn feed_location(
    context: &mut GrammarContext,
    term: Lexed,
    location: Location,
) -> Result<(), ParseError> {
    // The grammar lexer only needs fatal parse errors here. In GLR builds, successful feeds may
    // carry pruned-branch diagnostics, but lexer fallback decisions are driven by `can_feed`.
    context.feed_location(term, location).map(|_| ())
}

/// lex & feed stream to parser
/// For '%' directives and 'Group' variants,
/// First tries to feed the Compound token
/// if it failed, then feed the internal splitted tokens recursively
pub fn feed_recursive(input: TokenStream, context: &mut GrammarContext) -> Result<(), ParseError> {
    let mut input = input.into_iter().peekable();

    while let Some(next) = input.next() {
        let span = next.span();
        match next {
            TokenTree::Ident(ident) => {
                let location = context.userdata_mut().span_manager.add_span(span);
                let location = Location::Range(location, location + 1);
                match ident_to_keyword(ident.clone()) {
                    Some(keyword) => {
                        if context.try_can_feed(&keyword)? {
                            feed_location(context, keyword, location)?;
                        } else {
                            feed_location(context, Lexed::Ident(ident), location)?;
                        }
                    }
                    _ => {
                        feed_location(context, Lexed::Ident(ident), location)?;
                    }
                }
            }
            TokenTree::Punct(punct) => {
                let location = context.userdata_mut().span_manager.add_span(span);
                let location = Location::Range(location, location + 1);

                match punct.as_char() {
                    ':' => feed_location(context, Lexed::Colon(punct), location)?,
                    ';' => feed_location(context, Lexed::Semicolon(punct), location)?,
                    '|' => feed_location(context, Lexed::Pipe(punct), location)?,
                    '+' => feed_location(context, Lexed::Plus(punct), location)?,
                    '*' => feed_location(context, Lexed::Star(punct), location)?,
                    '?' => feed_location(context, Lexed::Question(punct), location)?,
                    '^' => feed_location(context, Lexed::Caret(punct), location)?,
                    '-' => feed_location(context, Lexed::Minus(punct), location)?,
                    '=' => feed_location(context, Lexed::Equal(punct), location)?,
                    '!' => feed_location(context, Lexed::Exclamation(punct), location)?,
                    '.' => feed_location(context, Lexed::Dot(punct), location)?,
                    '%' => feed_location(context, Lexed::Percent(punct), location)?,
                    '$' => feed_location(context, Lexed::Dollar(punct), location)?,
                    ',' => feed_location(context, Lexed::Comma(punct), location)?,
                    _ => feed_location(context, Lexed::OtherPunct(punct), location)?,
                }
            }
            TokenTree::Group(group) => match group.delimiter() {
                Delimiter::Parenthesis => {
                    let token = Lexed::ParenGroup(group);
                    if context.try_can_feed(&token)? {
                        let location = context.userdata_mut().span_manager.add_span(span);
                        let location = Location::Range(location, location + 1);
                        feed_location(context, token, location)?;
                    } else {
                        let Lexed::ParenGroup(group) = token else {
                            unreachable!();
                        };

                        let open_span = group.span_open();
                        let open_location = context
                            .userdata_mut()
                            .span_manager
                            .add_span(open_span.clone());
                        let open_location = Location::Range(open_location, open_location + 1);

                        // feed the splitted tokens
                        feed_location(context, Lexed::LParen, open_location)?;
                        feed_recursive(group.stream(), context)?;

                        let close_span = group.span_close();
                        let close_location = context
                            .userdata_mut()
                            .span_manager
                            .add_span(close_span.clone());
                        let close_location = Location::Range(close_location, close_location + 1);
                        feed_location(context, Lexed::RParen, close_location)?;
                    }
                }
                Delimiter::Brace => {
                    let location = context.userdata_mut().span_manager.add_span(span);
                    let location = Location::Range(location, location + 1);
                    // Whitespace is not reliable in a macro token stream. A numeric
                    // group is a suffix only where a pattern can actually continue.
                    if let Some(counts) = super::args::Bounds::parse(group.stream())
                        && context.can_feed(&Lexed::Bounds(group.clone(), counts))
                    {
                        feed_location(context, Lexed::Bounds(group, counts), location)?;
                    } else {
                        feed_location(context, Lexed::BraceGroup(group), location)?;
                    }
                }
                Delimiter::Bracket => {
                    let token = Lexed::BracketGroup(group);
                    if context.try_can_feed(&token)? {
                        let location = context.userdata_mut().span_manager.add_span(span);
                        let location = Location::Range(location, location + 1);
                        feed_location(context, token, location)?;
                    } else {
                        let Lexed::BracketGroup(group) = token else {
                            unreachable!();
                        };
                        let open_span = group.span_open();
                        let open_location = context
                            .userdata_mut()
                            .span_manager
                            .add_span(open_span.clone());
                        let open_location = Location::Range(open_location, open_location + 1);
                        // feed the splitted tokens
                        feed_location(context, Lexed::LBracket, open_location)?;
                        feed_recursive(group.stream(), context)?;

                        let close_span = group.span_close();
                        let close_location = context
                            .userdata_mut()
                            .span_manager
                            .add_span(close_span.clone());
                        let close_location = Location::Range(close_location, close_location + 1);
                        feed_location(context, Lexed::RBracket, close_location)?;
                    }
                }
                _ => {
                    let location = context.userdata_mut().span_manager.add_span(span);
                    let location = Location::Range(location, location + 1);
                    // for now, compound for nonegroup is not in syntax, so ignore it
                    feed_location(context, Lexed::NoneGroup(group), location)?;
                }
            },
            TokenTree::Literal(literal) => {
                let lit = match syn::parse2::<syn::Lit>(literal.to_token_stream()) {
                    Ok(lit) => lit,
                    Err(e) => {
                        unreachable!(
                            "Failed to parse literal token: {}, error: {}",
                            literal.to_string(),
                            e
                        )
                    }
                };
                let term = match lit {
                    syn::Lit::Int(i) => Lexed::IntLiteral(i),
                    syn::Lit::Byte(b) => Lexed::ByteLiteral(b),
                    syn::Lit::ByteStr(bs) => Lexed::ByteStrLiteral(bs),
                    syn::Lit::Char(c) => Lexed::CharLiteral(c),
                    syn::Lit::Str(s) => Lexed::StrLiteral(s),
                    _ => Lexed::OtherLiteral(lit),
                };
                let location = context.userdata_mut().span_manager.add_span(span);
                let location = Location::Range(location, location + 1);
                feed_location(context, term, location)?
            }
        };
    }
    Ok(())
}
