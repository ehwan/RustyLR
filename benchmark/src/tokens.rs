//! Token and AST definitions shared by the first-result and enumeration benchmarks.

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
    TagValuelessNtPlus,
    TagValuelessNtStar,
    TagValuelessSepNt,
    TagValuelessNtAction,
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

/// Non-Copy token type carrying owned `String` payloads for `ast_lang`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AstToken {
    Fn,
    Let,
    If,
    Else,
    Return,
    Raw,
    Ident(String),
    StrLit(String),
    Int(i64),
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
}

#[derive(Debug, Clone)]
pub enum AstExpr<A: std::alloc::Allocator = std::alloc::Global> {
    BinOp(u8, Box<AstExpr<A>>, Box<AstExpr<A>>),
    Call {
        callee: String,
        args: Vec<AstExpr<A>, A>,
    },
    Ident(String),
    StrLit(String),
    Int(i64),
}

#[derive(Debug, Clone)]
pub enum AstStmt<A: std::alloc::Allocator = std::alloc::Global> {
    Let {
        name: String,
        ty: Option<String>,
        value: AstExpr<A>,
    },
    Return(Option<AstExpr<A>>),
    If {
        cond: AstExpr<A>,
        then_blk: Vec<AstStmt<A>, A>,
        else_blk: Option<Vec<AstStmt<A>, A>>,
    },
    Expr(AstExpr<A>),
}

#[derive(Debug, Clone)]
pub enum AstItem<A: std::alloc::Allocator = std::alloc::Global> {
    Func {
        name: String,
        params: Vec<(String, String), A>,
        ret: Option<String>,
        body: Vec<AstStmt<A>, A>,
    },
    Raw(Vec<AstToken, A>),
}

// Derive would require the allocator itself to implement PartialEq.
// Only the syntax and payloads participate in the untimed cross-check.
impl<A: std::alloc::Allocator> PartialEq for AstExpr<A> {
    fn eq(&self, rhs: &Self) -> bool {
        use AstExpr::*;
        match (self, rhs) {
            (BinOp(x, a, b), BinOp(y, c, d)) => (x, a, b) == (y, c, d),
            (Call { callee: a, args: b }, Call { callee: c, args: d }) => (a, b) == (c, d),
            (Ident(a), Ident(b)) | (StrLit(a), StrLit(b)) => a == b,
            (Int(a), Int(b)) => a == b,
            _ => false,
        }
    }
}
impl<A: std::alloc::Allocator> Eq for AstExpr<A> {}
impl<A: std::alloc::Allocator> PartialEq for AstStmt<A> {
    fn eq(&self, rhs: &Self) -> bool {
        use AstStmt::*;
        match (self, rhs) {
            (
                Let {
                    name: a,
                    ty: b,
                    value: c,
                },
                Let {
                    name: d,
                    ty: e,
                    value: f,
                },
            ) => (a, b, c) == (d, e, f),
            (Return(a), Return(b)) => a == b,
            (
                If {
                    cond: a,
                    then_blk: b,
                    else_blk: c,
                },
                If {
                    cond: d,
                    then_blk: e,
                    else_blk: f,
                },
            ) => (a, b, c) == (d, e, f),
            (Expr(a), Expr(b)) => a == b,
            _ => false,
        }
    }
}
impl<A: std::alloc::Allocator> Eq for AstStmt<A> {}
impl<A: std::alloc::Allocator> PartialEq for AstItem<A> {
    fn eq(&self, rhs: &Self) -> bool {
        use AstItem::*;
        match (self, rhs) {
            (
                Func {
                    name: a,
                    params: b,
                    ret: c,
                    body: d,
                },
                Func {
                    name: e,
                    params: f,
                    ret: g,
                    body: h,
                },
            ) => (a, b, c, d) == (e, f, g, h),
            (Raw(a), Raw(b)) => a == b,
            _ => false,
        }
    }
}
impl<A: std::alloc::Allocator> Eq for AstItem<A> {}
impl AstItem {
    pub fn checksum(&self) -> u64 {
        match self {
            AstItem::Func {
                name,
                params,
                ret,
                body,
            } => {
                let mut h = name.len() as u64;
                for (n, t) in params {
                    h = h
                        .wrapping_mul(31)
                        .wrapping_add(n.len() as u64)
                        .wrapping_add(t.len() as u64);
                }
                if let Some(r) = ret {
                    h = h.wrapping_mul(31).wrapping_add(r.len() as u64);
                }
                for s in body {
                    h = h.wrapping_mul(31).wrapping_add(s.checksum());
                }
                h
            }
            AstItem::Raw(toks) => (toks.len() as u64).wrapping_mul(97),
        }
    }
}

impl AstStmt {
    pub fn checksum(&self) -> u64 {
        match self {
            AstStmt::Let { name, ty, value } => (name.len() as u64)
                .wrapping_add(ty.as_ref().map_or(0, |s| s.len() as u64))
                .wrapping_add(value.checksum()),
            AstStmt::Return(v) => 17u64.wrapping_add(v.as_ref().map_or(0, AstExpr::checksum)),
            AstStmt::If {
                cond,
                then_blk,
                else_blk,
            } => {
                let mut h = cond.checksum().wrapping_add(29);
                for s in then_blk {
                    h = h.wrapping_mul(13).wrapping_add(s.checksum());
                }
                if let Some(eb) = else_blk {
                    for s in eb {
                        h = h.wrapping_mul(17).wrapping_add(s.checksum());
                    }
                }
                h
            }
            AstStmt::Expr(e) => e.checksum().wrapping_add(3),
        }
    }
}

impl AstExpr {
    pub fn checksum(&self) -> u64 {
        match self {
            AstExpr::BinOp(op, a, b) => (*op as u64)
                .wrapping_add(a.checksum().wrapping_mul(7))
                .wrapping_add(b.checksum().wrapping_mul(11)),
            AstExpr::Call { callee, args } => args.iter().fold(callee.len() as u64, |acc, e| {
                acc.wrapping_mul(19).wrapping_add(e.checksum())
            }),
            AstExpr::Ident(s) => (s.len() as u64).wrapping_add(5),
            AstExpr::StrLit(s) => (s.len() as u64).wrapping_add(9),
            AstExpr::Int(v) => *v as u64,
        }
    }
}

/// Token type for `large_dsl_sparse` (SQL + Systems DSL with >256 states).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DslToken {
    Select,
    Distinct,
    From,
    Where,
    Join,
    Inner,
    Left,
    Right,
    Outer,
    On,
    Group,
    By,
    Having,
    Order,
    Asc,
    Desc,
    Limit,
    Offset,
    As,
    Insert,
    Into,
    Values,
    Update,
    Set,
    Delete,
    Create,
    Table,
    Index,
    Unique,
    Primary,
    Key,
    Not,
    Null,
    Default,
    And,
    Or,
    In,
    Is,
    Case,
    When,
    Then,
    Else,
    End,
    Fn,
    Struct,
    Enum,
    Let,
    Mut,
    If,
    While,
    For,
    Return,
    Match,
    True,
    False,
    Ident(u32),
    Int(u64),
    Str(u32),
    LParen,
    RParen,
    LBrace,
    RBrace,
    LBracket,
    RBracket,
    Comma,
    Semi,
    Colon,
    Dot,
    Arrow,
    FatArrow,
    Eq,
    EqEq,
    Neq,
    Lt,
    Le,
    Gt,
    Ge,
    Plus,
    Minus,
    Star,
    Slash,
    Percent,
    Pipe,
}

/// Non-Copy token type for C-style GLR ambiguity (`c_ambig_glr`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CAmbigToken {
    Typedef,
    Ident(String),
    Int(i64),
    Star,
    Plus,
    LParen,
    RParen,
    Semi,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct CAmbigUserData {
    pub strict_types: bool,
    pub typedefs: Vec<String>,
}

impl CAmbigUserData {
    pub fn is_typedef(&self, name: &str) -> bool {
        self.typedefs.iter().any(|t| t == name)
    }
}

/// Token type for panic-mode `error_recovery` grammar.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ErrToken {
    Let,
    Return,
    Ident(u32),
    Num(u64),
    Eq,
    Plus,
    Star,
    LParen,
    RParen,
    LBrace,
    RBrace,
    Semi,
    Bad,
}

/// Token type for `deep_reduce_chain` grammar.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChainToken {
    TagRightRec,
    TagLayered,
    Item(u32),
    Op0,
    Op1,
    Op2,
    Op3,
    Op4,
    Semi,
}
