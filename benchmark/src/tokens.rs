/// Shared token definitions for benchmark grammars so deterministic and GLR parsers
/// consume the exact same token streams without conversion overhead.

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LangToken {
    // Keywords (including multi-token keyword chains)
    Create,
    Or,
    Replace,
    Table,
    Drop,
    If,
    Exists,
    View,
    Pub,
    Async,
    Unsafe,
    Fn,
    Let,
    Mut,
    Return,
    Else,

    // Identifiers and literals
    Ident(u32),
    Int(u64),
    TypeName(u32),

    // Punctuation & operators
    LParen,
    RParen,
    LBrace,
    RBrace,
    LBracket,
    RBracket,
    Comma,
    Semi,
    Colon,
    Arrow,
    Eq,
    Plus,
    Minus,
    Star,
    Slash,
    Hash,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RepToken {
    // Dispatch tags selecting which micro-benchmark rule runs
    TagValuedTPlus,
    TagValuelessTPlus,
    TagValuelessTStar,
    TagValuedNtPlus,
    TagSepT,
    TagSepNt,
    TagOpt,
    TagLitChain,

    // Payload tokens
    Item(u32),
    Num(u64),
    Comma,
    LParen,
    RParen,
    OptA,
    OptB,

    // 6-token keyword chain
    Kw1,
    Kw2,
    Kw3,
    Kw4,
    Kw5,
    Kw6,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GlrToken {
    TagExpr,
    TagBacktrack,
    Num(u64),
    Plus,
    Star,
    TokA,
    TokB,
    TokC,
}
