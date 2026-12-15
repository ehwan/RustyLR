
// ================================User Codes Begin================================
use crate::tokens::DslToken;

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 84
# of states: 873

0: Script -> TopItem+
1: TopItem -> SelectStmt semi
2: TopItem -> InsertStmt semi
3: TopItem -> UpdateStmt semi
4: TopItem -> DeleteStmt semi
5: TopItem -> CreateTableStmt semi
6: TopItem -> CreateIndexStmt semi
7: TopItem -> FnDecl
8: TopItem -> StructDecl
9: TopItem -> EnumDecl
10: SelectStmt -> kw_select kw_distinct? $sep(ProjItem, comma, +) FromClause? WhereClause? GroupClause? HavingClause? OrderClause? LimitClause?
11: ProjItem -> star
12: ProjItem -> Expr (kw_as, ident)?
13: FromClause -> kw_from TableRef JoinClause*
14: TableRef -> ident (kw_as, ident)?
15: TableRef -> lparen SelectStmt rparen kw_as ident
16: JoinClause -> JoinKind TableRef kw_on Expr
17: JoinKind -> kw_join
18: JoinKind -> kw_inner kw_join
19: JoinKind -> kw_left kw_join
20: JoinKind -> kw_left kw_outer kw_join
21: JoinKind -> kw_right kw_join
22: JoinKind -> kw_right kw_outer kw_join
23: WhereClause -> kw_where Expr
24: GroupClause -> kw_group kw_by $sep(Expr, comma, +)
25: HavingClause -> kw_having Expr
26: OrderClause -> kw_order kw_by $sep(OrderItem, comma, +)
27: OrderItem -> Expr OrderDir?
28: OrderDir -> kw_asc
29: OrderDir -> kw_desc
30: LimitClause -> kw_limit int_lit (kw_offset, int_lit)?
31: InsertStmt -> kw_insert kw_into ident (lparen, $sep(ident, comma, +), rparen)? kw_values $sep(ValueRow, comma, +)
32: ValueRow -> lparen $sep(Expr, comma, +) rparen
33: UpdateStmt -> kw_update ident kw_set $sep(AssignItem, comma, +) WhereClause?
34: AssignItem -> ident eq Expr
35: DeleteStmt -> kw_delete kw_from ident WhereClause?
36: CreateTableStmt -> kw_create kw_table ident lparen $sep(ColDef, comma, +) rparen
37: ColDef -> ident TypeExpr ColConstraint*
38: ColConstraint -> kw_primary kw_key
39: ColConstraint -> kw_not kw_null
40: ColConstraint -> kw_unique
41: ColConstraint -> kw_default Expr
42: CreateIndexStmt -> kw_create kw_unique? kw_index ident kw_on ident lparen $sep(ident, comma, +) rparen
43: FnDecl -> kw_fn ident lparen $sep(FnParam, comma, *) rparen (arrow, TypeExpr)? Block
44: FnParam -> kw_mut? ident colon TypeExpr
45: StructDecl -> kw_struct ident lbrace $sep(StructField, comma, *) rbrace
46: StructField -> ident colon TypeExpr
47: EnumDecl -> kw_enum ident lbrace $sep(EnumVariant, comma, +) rbrace
48: EnumVariant -> ident (lparen, $sep(TypeExpr, comma, +), rparen)?
49: TypeExpr -> ident
50: TypeExpr -> lbracket TypeExpr semi int_lit rbracket
51: TypeExpr -> lparen $sep(TypeExpr, comma, +) rparen
52: Block -> lbrace Stmt* rbrace
53: Stmt -> kw_let kw_mut? ident (colon, TypeExpr)? eq Expr semi
54: Stmt -> kw_if Expr Block (kw_else, Block)?
55: Stmt -> kw_while Expr Block
56: Stmt -> kw_for ident kw_in Expr Block
57: Stmt -> kw_match Expr lbrace $sep(MatchArm, comma, +) rbrace
58: Stmt -> kw_return Expr? semi
59: Stmt -> Expr semi
60: MatchArm -> Pattern fat_arrow Expr
61: Pattern -> ident
62: Pattern -> int_lit
63: Pattern -> Pattern pipe Pattern
64: Expr -> Expr kw_or Expr
65: Expr -> Expr kw_and Expr
66: Expr -> Expr eqeq Expr
67: Expr -> Expr neq Expr
68: Expr -> Expr lt Expr
69: Expr -> Expr le Expr
70: Expr -> Expr gt Expr
71: Expr -> Expr ge Expr
72: Expr -> Expr plus Expr
73: Expr -> Expr minus Expr
74: Expr -> Expr star Expr
75: Expr -> Expr slash Expr
76: Expr -> Expr percent Expr
77: Expr -> kw_not Expr
78: Expr -> Expr kw_is kw_not? kw_null
79: Expr -> Expr kw_in lparen $sep(Expr, comma, +) rparen
80: Expr -> kw_case WhenBranch+ (kw_else, Expr)? kw_end
81: Expr -> PostfixExpr
82: WhenBranch -> kw_when Expr kw_then Expr
83: PostfixExpr -> PostfixExpr dot ident
84: PostfixExpr -> PostfixExpr lbracket Expr rbracket
85: PostfixExpr -> PostfixExpr lparen $sep(Expr, comma, *) rparen
86: PostfixExpr -> Atom
87: Atom -> ident
88: Atom -> int_lit
89: Atom -> str_lit
90: Atom -> kw_true
91: Atom -> kw_false
92: Atom -> kw_null
93: Atom -> lparen Expr rparen
94: Atom -> lbracket $sep(Expr, comma, *) rbracket
95: TopItem+ -> TopItem
96: TopItem+ -> TopItem+ TopItem
97: kw_distinct? -> kw_distinct
98: kw_distinct? -> 
99: $sep(ProjItem, comma, +) -> ProjItem
100: $sep(ProjItem, comma, +) -> $sep(ProjItem, comma, +) comma ProjItem
101: FromClause? -> FromClause
102: FromClause? -> 
103: WhereClause? -> WhereClause
104: WhereClause? -> 
105: GroupClause? -> GroupClause
106: GroupClause? -> 
107: HavingClause? -> HavingClause
108: HavingClause? -> 
109: OrderClause? -> OrderClause
110: OrderClause? -> 
111: LimitClause? -> LimitClause
112: LimitClause? -> 
113: (kw_as, ident) -> kw_as ident
114: (kw_as, ident)? -> (kw_as, ident)
115: (kw_as, ident)? -> 
116: JoinClause+ -> JoinClause
117: JoinClause+ -> JoinClause+ JoinClause
118: JoinClause* -> JoinClause+
119: JoinClause* -> 
120: $sep(Expr, comma, +) -> Expr
121: $sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
122: $sep(OrderItem, comma, +) -> OrderItem
123: $sep(OrderItem, comma, +) -> $sep(OrderItem, comma, +) comma OrderItem
124: OrderDir? -> OrderDir
125: OrderDir? -> 
126: (kw_offset, int_lit) -> kw_offset int_lit
127: (kw_offset, int_lit)? -> (kw_offset, int_lit)
128: (kw_offset, int_lit)? -> 
129: $sep(ident, comma, +) -> ident
130: $sep(ident, comma, +) -> $sep(ident, comma, +) comma ident
131: (lparen, $sep(ident, comma, +), rparen) -> lparen $sep(ident, comma, +) rparen
132: (lparen, $sep(ident, comma, +), rparen)? -> (lparen, $sep(ident, comma, +), rparen)
133: (lparen, $sep(ident, comma, +), rparen)? -> 
134: $sep(ValueRow, comma, +) -> ValueRow
135: $sep(ValueRow, comma, +) -> $sep(ValueRow, comma, +) comma ValueRow
136: $sep(AssignItem, comma, +) -> AssignItem
137: $sep(AssignItem, comma, +) -> $sep(AssignItem, comma, +) comma AssignItem
138: $sep(ColDef, comma, +) -> ColDef
139: $sep(ColDef, comma, +) -> $sep(ColDef, comma, +) comma ColDef
140: ColConstraint+ -> ColConstraint
141: ColConstraint+ -> ColConstraint+ ColConstraint
142: ColConstraint* -> ColConstraint+
143: ColConstraint* -> 
144: kw_unique? -> kw_unique
145: kw_unique? -> 
146: $sep(FnParam, comma, +) -> FnParam
147: $sep(FnParam, comma, +) -> $sep(FnParam, comma, +) comma FnParam
148: $sep(FnParam, comma, *) -> $sep(FnParam, comma, +)
149: $sep(FnParam, comma, *) -> 
150: (arrow, TypeExpr) -> arrow TypeExpr
151: (arrow, TypeExpr)? -> (arrow, TypeExpr)
152: (arrow, TypeExpr)? -> 
153: kw_mut? -> kw_mut
154: kw_mut? -> 
155: $sep(StructField, comma, +) -> StructField
156: $sep(StructField, comma, +) -> $sep(StructField, comma, +) comma StructField
157: $sep(StructField, comma, *) -> $sep(StructField, comma, +)
158: $sep(StructField, comma, *) -> 
159: $sep(EnumVariant, comma, +) -> EnumVariant
160: $sep(EnumVariant, comma, +) -> $sep(EnumVariant, comma, +) comma EnumVariant
161: $sep(TypeExpr, comma, +) -> TypeExpr
162: $sep(TypeExpr, comma, +) -> $sep(TypeExpr, comma, +) comma TypeExpr
163: (lparen, $sep(TypeExpr, comma, +), rparen) -> lparen $sep(TypeExpr, comma, +) rparen
164: (lparen, $sep(TypeExpr, comma, +), rparen)? -> (lparen, $sep(TypeExpr, comma, +), rparen)
165: (lparen, $sep(TypeExpr, comma, +), rparen)? -> 
166: Stmt+ -> Stmt
167: Stmt+ -> Stmt+ Stmt
168: Stmt* -> Stmt+
169: Stmt* -> 
170: (colon, TypeExpr) -> colon TypeExpr
171: (colon, TypeExpr)? -> (colon, TypeExpr)
172: (colon, TypeExpr)? -> 
173: (kw_else, Block) -> kw_else Block
174: (kw_else, Block)? -> (kw_else, Block)
175: (kw_else, Block)? -> 
176: $sep(MatchArm, comma, +) -> MatchArm
177: $sep(MatchArm, comma, +) -> $sep(MatchArm, comma, +) comma MatchArm
178: Expr? -> Expr
179: Expr? -> 
180: kw_not? -> kw_not
181: kw_not? -> 
182: WhenBranch+ -> WhenBranch
183: WhenBranch+ -> WhenBranch+ WhenBranch
184: (kw_else, Expr) -> kw_else Expr
185: (kw_else, Expr)? -> (kw_else, Expr)
186: (kw_else, Expr)? -> 
187: $sep(Expr, comma, *) -> $sep(Expr, comma, +)
188: $sep(Expr, comma, *) -> 
189: Augmented -> VirtualStart(0) Script eof

*/
// =============================Generated Codes Begin==============================
#[allow(non_camel_case_types, dead_code)]
pub type ScriptContext = ::rusty_lr::parser::deterministic::Context<
    Parser,
    Data,
    ScriptExtracter,
    u16,
>;
#[allow(non_camel_case_types, dead_code)]
pub type Rule = ::rusty_lr::production::Production<TerminalClasses, NonTerminals>;
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::SparseFlatTables<
    TerminalClasses,
    NonTerminals,
    u8,
    u16,
>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr::parser::deterministic::ParseError<
    DslToken,
    ::rusty_lr::DefaultLocation,
    ::rusty_lr::DefaultReduceActionError,
    (),
>;
/// A enum that represents terminal classes
#[allow(non_camel_case_types, dead_code)]
#[derive(
    Clone,
    Copy,
    std::hash::Hash,
    std::cmp::PartialEq,
    std::cmp::Eq,
    std::cmp::PartialOrd,
    std::cmp::Ord
)]
#[repr(u8)]
pub enum TerminalClasses {
    kw_select,
    kw_distinct,
    kw_from,
    kw_where,
    kw_join,
    kw_inner,
    kw_left,
    kw_right,
    kw_outer,
    kw_on,
    kw_group,
    kw_by,
    kw_having,
    kw_order,
    kw_asc,
    kw_desc,
    kw_limit,
    kw_offset,
    kw_as,
    kw_insert,
    kw_into,
    kw_values,
    kw_update,
    kw_set,
    kw_delete,
    kw_create,
    kw_table,
    kw_index,
    kw_unique,
    kw_primary,
    kw_key,
    kw_not,
    kw_null,
    kw_default,
    kw_and,
    kw_or,
    kw_in,
    kw_is,
    kw_case,
    kw_when,
    kw_then,
    kw_else,
    kw_end,
    kw_fn,
    kw_struct,
    kw_enum,
    kw_let,
    kw_mut,
    kw_if,
    kw_while,
    kw_for,
    kw_return,
    kw_match,
    kw_true,
    kw_false,
    ident,
    int_lit,
    str_lit,
    lparen,
    rparen,
    lbrace,
    rbrace,
    lbracket,
    rbracket,
    comma,
    semi,
    colon,
    dot,
    arrow,
    fat_arrow,
    eq,
    eqeq,
    neq,
    lt,
    le,
    gt,
    ge,
    plus,
    minus,
    star,
    slash,
    percent,
    pipe,
    __rustylr_other_terminals,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 87usize, "Terminal class index {} is out of bounds (max {})", value,
            87usize
        );
        unsafe { ::std::mem::transmute(value as u8) }
    }
}
impl ::rusty_lr::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = DslToken;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::kw_select => "kw_select",
            TerminalClasses::kw_distinct => "kw_distinct",
            TerminalClasses::kw_from => "kw_from",
            TerminalClasses::kw_where => "kw_where",
            TerminalClasses::kw_join => "kw_join",
            TerminalClasses::kw_inner => "kw_inner",
            TerminalClasses::kw_left => "kw_left",
            TerminalClasses::kw_right => "kw_right",
            TerminalClasses::kw_outer => "kw_outer",
            TerminalClasses::kw_on => "kw_on",
            TerminalClasses::kw_group => "kw_group",
            TerminalClasses::kw_by => "kw_by",
            TerminalClasses::kw_having => "kw_having",
            TerminalClasses::kw_order => "kw_order",
            TerminalClasses::kw_asc => "kw_asc",
            TerminalClasses::kw_desc => "kw_desc",
            TerminalClasses::kw_limit => "kw_limit",
            TerminalClasses::kw_offset => "kw_offset",
            TerminalClasses::kw_as => "kw_as",
            TerminalClasses::kw_insert => "kw_insert",
            TerminalClasses::kw_into => "kw_into",
            TerminalClasses::kw_values => "kw_values",
            TerminalClasses::kw_update => "kw_update",
            TerminalClasses::kw_set => "kw_set",
            TerminalClasses::kw_delete => "kw_delete",
            TerminalClasses::kw_create => "kw_create",
            TerminalClasses::kw_table => "kw_table",
            TerminalClasses::kw_index => "kw_index",
            TerminalClasses::kw_unique => "kw_unique",
            TerminalClasses::kw_primary => "kw_primary",
            TerminalClasses::kw_key => "kw_key",
            TerminalClasses::kw_not => "kw_not",
            TerminalClasses::kw_null => "kw_null",
            TerminalClasses::kw_default => "kw_default",
            TerminalClasses::kw_and => "kw_and",
            TerminalClasses::kw_or => "kw_or",
            TerminalClasses::kw_in => "kw_in",
            TerminalClasses::kw_is => "kw_is",
            TerminalClasses::kw_case => "kw_case",
            TerminalClasses::kw_when => "kw_when",
            TerminalClasses::kw_then => "kw_then",
            TerminalClasses::kw_else => "kw_else",
            TerminalClasses::kw_end => "kw_end",
            TerminalClasses::kw_fn => "kw_fn",
            TerminalClasses::kw_struct => "kw_struct",
            TerminalClasses::kw_enum => "kw_enum",
            TerminalClasses::kw_let => "kw_let",
            TerminalClasses::kw_mut => "kw_mut",
            TerminalClasses::kw_if => "kw_if",
            TerminalClasses::kw_while => "kw_while",
            TerminalClasses::kw_for => "kw_for",
            TerminalClasses::kw_return => "kw_return",
            TerminalClasses::kw_match => "kw_match",
            TerminalClasses::kw_true => "kw_true",
            TerminalClasses::kw_false => "kw_false",
            TerminalClasses::ident => "ident",
            TerminalClasses::int_lit => "int_lit",
            TerminalClasses::str_lit => "str_lit",
            TerminalClasses::lparen => "lparen",
            TerminalClasses::rparen => "rparen",
            TerminalClasses::lbrace => "lbrace",
            TerminalClasses::rbrace => "rbrace",
            TerminalClasses::lbracket => "lbracket",
            TerminalClasses::rbracket => "rbracket",
            TerminalClasses::comma => "comma",
            TerminalClasses::semi => "semi",
            TerminalClasses::colon => "colon",
            TerminalClasses::dot => "dot",
            TerminalClasses::arrow => "arrow",
            TerminalClasses::fat_arrow => "fat_arrow",
            TerminalClasses::eq => "eq",
            TerminalClasses::eqeq => "eqeq",
            TerminalClasses::neq => "neq",
            TerminalClasses::lt => "lt",
            TerminalClasses::le => "le",
            TerminalClasses::gt => "gt",
            TerminalClasses::ge => "ge",
            TerminalClasses::plus => "plus",
            TerminalClasses::minus => "minus",
            TerminalClasses::star => "star",
            TerminalClasses::slash => "slash",
            TerminalClasses::percent => "percent",
            TerminalClasses::pipe => "pipe",
            TerminalClasses::__rustylr_other_terminals => "__rustylr_other_terminals",
            TerminalClasses::error => "error",
            TerminalClasses::eof => "eof",
            TerminalClasses::VirtualStart0 => "virtual_start",
        }
    }
    #[inline]
    fn to_usize(&self) -> usize {
        *self as usize
    }
    #[inline]
    fn from_term(terminal: &Self::Term) -> Self {
        #[allow(unreachable_patterns, unused_variables)]
        match terminal {
            DslToken::Select => TerminalClasses::kw_select,
            DslToken::Distinct => TerminalClasses::kw_distinct,
            DslToken::From => TerminalClasses::kw_from,
            DslToken::Where => TerminalClasses::kw_where,
            DslToken::Join => TerminalClasses::kw_join,
            DslToken::Inner => TerminalClasses::kw_inner,
            DslToken::Left => TerminalClasses::kw_left,
            DslToken::Right => TerminalClasses::kw_right,
            DslToken::Outer => TerminalClasses::kw_outer,
            DslToken::On => TerminalClasses::kw_on,
            DslToken::Group => TerminalClasses::kw_group,
            DslToken::By => TerminalClasses::kw_by,
            DslToken::Having => TerminalClasses::kw_having,
            DslToken::Order => TerminalClasses::kw_order,
            DslToken::Asc => TerminalClasses::kw_asc,
            DslToken::Desc => TerminalClasses::kw_desc,
            DslToken::Limit => TerminalClasses::kw_limit,
            DslToken::Offset => TerminalClasses::kw_offset,
            DslToken::As => TerminalClasses::kw_as,
            DslToken::Insert => TerminalClasses::kw_insert,
            DslToken::Into => TerminalClasses::kw_into,
            DslToken::Values => TerminalClasses::kw_values,
            DslToken::Update => TerminalClasses::kw_update,
            DslToken::Set => TerminalClasses::kw_set,
            DslToken::Delete => TerminalClasses::kw_delete,
            DslToken::Create => TerminalClasses::kw_create,
            DslToken::Table => TerminalClasses::kw_table,
            DslToken::Index => TerminalClasses::kw_index,
            DslToken::Unique => TerminalClasses::kw_unique,
            DslToken::Primary => TerminalClasses::kw_primary,
            DslToken::Key => TerminalClasses::kw_key,
            DslToken::Not => TerminalClasses::kw_not,
            DslToken::Null => TerminalClasses::kw_null,
            DslToken::Default => TerminalClasses::kw_default,
            DslToken::And => TerminalClasses::kw_and,
            DslToken::Or => TerminalClasses::kw_or,
            DslToken::In => TerminalClasses::kw_in,
            DslToken::Is => TerminalClasses::kw_is,
            DslToken::Case => TerminalClasses::kw_case,
            DslToken::When => TerminalClasses::kw_when,
            DslToken::Then => TerminalClasses::kw_then,
            DslToken::Else => TerminalClasses::kw_else,
            DslToken::End => TerminalClasses::kw_end,
            DslToken::Fn => TerminalClasses::kw_fn,
            DslToken::Struct => TerminalClasses::kw_struct,
            DslToken::Enum => TerminalClasses::kw_enum,
            DslToken::Let => TerminalClasses::kw_let,
            DslToken::Mut => TerminalClasses::kw_mut,
            DslToken::If => TerminalClasses::kw_if,
            DslToken::While => TerminalClasses::kw_while,
            DslToken::For => TerminalClasses::kw_for,
            DslToken::Return => TerminalClasses::kw_return,
            DslToken::Match => TerminalClasses::kw_match,
            DslToken::True => TerminalClasses::kw_true,
            DslToken::False => TerminalClasses::kw_false,
            DslToken::Ident(_) => TerminalClasses::ident,
            DslToken::Int(_) => TerminalClasses::int_lit,
            DslToken::Str(_) => TerminalClasses::str_lit,
            DslToken::LParen => TerminalClasses::lparen,
            DslToken::RParen => TerminalClasses::rparen,
            DslToken::LBrace => TerminalClasses::lbrace,
            DslToken::RBrace => TerminalClasses::rbrace,
            DslToken::LBracket => TerminalClasses::lbracket,
            DslToken::RBracket => TerminalClasses::rbracket,
            DslToken::Comma => TerminalClasses::comma,
            DslToken::Semi => TerminalClasses::semi,
            DslToken::Colon => TerminalClasses::colon,
            DslToken::Dot => TerminalClasses::dot,
            DslToken::Arrow => TerminalClasses::arrow,
            DslToken::FatArrow => TerminalClasses::fat_arrow,
            DslToken::Eq => TerminalClasses::eq,
            DslToken::EqEq => TerminalClasses::eqeq,
            DslToken::Neq => TerminalClasses::neq,
            DslToken::Lt => TerminalClasses::lt,
            DslToken::Le => TerminalClasses::le,
            DslToken::Gt => TerminalClasses::gt,
            DslToken::Ge => TerminalClasses::ge,
            DslToken::Plus => TerminalClasses::plus,
            DslToken::Minus => TerminalClasses::minus,
            DslToken::Star => TerminalClasses::star,
            DslToken::Slash => TerminalClasses::slash,
            DslToken::Percent => TerminalClasses::percent,
            DslToken::Pipe => TerminalClasses::pipe,
            _ => TerminalClasses::__rustylr_other_terminals,
        }
    }
    fn from_virtual_start(branch_idx: u32) -> Self {
        match branch_idx {
            0u32 => Self::VirtualStart0,
            _ => panic!("Invalid virtual start branch index: {}", branch_idx),
        }
    }
}
impl std::fmt::Display for TerminalClasses {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for TerminalClasses {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
/// An enum that represents non-terminal symbols
#[allow(non_camel_case_types, dead_code)]
#[derive(
    Clone,
    Copy,
    std::hash::Hash,
    std::cmp::PartialEq,
    std::cmp::Eq,
    std::cmp::PartialOrd,
    std::cmp::Ord
)]
#[repr(u8)]
pub enum NonTerminals {
    Script,
    TopItem,
    SelectStmt,
    ProjItem,
    FromClause,
    TableRef,
    JoinClause,
    JoinKind,
    WhereClause,
    GroupClause,
    HavingClause,
    OrderClause,
    OrderItem,
    OrderDir,
    LimitClause,
    InsertStmt,
    ValueRow,
    UpdateStmt,
    AssignItem,
    DeleteStmt,
    CreateTableStmt,
    ColDef,
    ColConstraint,
    CreateIndexStmt,
    FnDecl,
    FnParam,
    StructDecl,
    StructField,
    EnumDecl,
    EnumVariant,
    TypeExpr,
    Block,
    Stmt,
    MatchArm,
    Pattern,
    Expr,
    WhenBranch,
    PostfixExpr,
    Atom,
    _TopItemPlus39,
    _kw_distinctQuestion40,
    _ProjItemSepPlus41,
    _FromClauseQuestion42,
    _WhereClauseQuestion43,
    _GroupClauseQuestion44,
    _HavingClauseQuestion45,
    _OrderClauseQuestion46,
    _LimitClauseQuestion47,
    _Group48,
    __Group48Question49,
    _JoinClausePlus50,
    _JoinClauseStar51,
    _ExprSepPlus52,
    _OrderItemSepPlus53,
    _OrderDirQuestion54,
    _Group55,
    __Group55Question56,
    _identSepPlus57,
    _Group58,
    __Group58Question59,
    _ValueRowSepPlus60,
    _AssignItemSepPlus61,
    _ColDefSepPlus62,
    _ColConstraintPlus63,
    _ColConstraintStar64,
    _kw_uniqueQuestion65,
    _FnParamSepPlus66,
    _FnParamSepStar67,
    _Group68,
    __Group68Question69,
    _kw_mutQuestion70,
    _StructFieldSepPlus71,
    _StructFieldSepStar72,
    _EnumVariantSepPlus73,
    _TypeExprSepPlus74,
    _Group75,
    __Group75Question76,
    _StmtPlus77,
    _StmtStar78,
    _Group79,
    __Group79Question80,
    _Group81,
    __Group81Question82,
    _MatchArmSepPlus83,
    _ExprQuestion84,
    _kw_notQuestion85,
    _WhenBranchPlus86,
    _Group87,
    __Group87Question88,
    _ExprSepStar89,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 91usize, "Non-terminal index {} is out of bounds (max {})", value,
            91usize
        );
        unsafe { ::std::mem::transmute(value as u8) }
    }
}
impl std::fmt::Display for NonTerminals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for NonTerminals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl ::rusty_lr::parser::nonterminal::NonTerminal for NonTerminals {
    fn as_str(&self) -> &'static str {
        match self {
            NonTerminals::Script => "Script",
            NonTerminals::TopItem => "TopItem",
            NonTerminals::SelectStmt => "SelectStmt",
            NonTerminals::ProjItem => "ProjItem",
            NonTerminals::FromClause => "FromClause",
            NonTerminals::TableRef => "TableRef",
            NonTerminals::JoinClause => "JoinClause",
            NonTerminals::JoinKind => "JoinKind",
            NonTerminals::WhereClause => "WhereClause",
            NonTerminals::GroupClause => "GroupClause",
            NonTerminals::HavingClause => "HavingClause",
            NonTerminals::OrderClause => "OrderClause",
            NonTerminals::OrderItem => "OrderItem",
            NonTerminals::OrderDir => "OrderDir",
            NonTerminals::LimitClause => "LimitClause",
            NonTerminals::InsertStmt => "InsertStmt",
            NonTerminals::ValueRow => "ValueRow",
            NonTerminals::UpdateStmt => "UpdateStmt",
            NonTerminals::AssignItem => "AssignItem",
            NonTerminals::DeleteStmt => "DeleteStmt",
            NonTerminals::CreateTableStmt => "CreateTableStmt",
            NonTerminals::ColDef => "ColDef",
            NonTerminals::ColConstraint => "ColConstraint",
            NonTerminals::CreateIndexStmt => "CreateIndexStmt",
            NonTerminals::FnDecl => "FnDecl",
            NonTerminals::FnParam => "FnParam",
            NonTerminals::StructDecl => "StructDecl",
            NonTerminals::StructField => "StructField",
            NonTerminals::EnumDecl => "EnumDecl",
            NonTerminals::EnumVariant => "EnumVariant",
            NonTerminals::TypeExpr => "TypeExpr",
            NonTerminals::Block => "Block",
            NonTerminals::Stmt => "Stmt",
            NonTerminals::MatchArm => "MatchArm",
            NonTerminals::Pattern => "Pattern",
            NonTerminals::Expr => "Expr",
            NonTerminals::WhenBranch => "WhenBranch",
            NonTerminals::PostfixExpr => "PostfixExpr",
            NonTerminals::Atom => "Atom",
            NonTerminals::_TopItemPlus39 => "TopItem+",
            NonTerminals::_kw_distinctQuestion40 => "kw_distinct?",
            NonTerminals::_ProjItemSepPlus41 => "$sep(ProjItem, comma, +)",
            NonTerminals::_FromClauseQuestion42 => "FromClause?",
            NonTerminals::_WhereClauseQuestion43 => "WhereClause?",
            NonTerminals::_GroupClauseQuestion44 => "GroupClause?",
            NonTerminals::_HavingClauseQuestion45 => "HavingClause?",
            NonTerminals::_OrderClauseQuestion46 => "OrderClause?",
            NonTerminals::_LimitClauseQuestion47 => "LimitClause?",
            NonTerminals::_Group48 => "(kw_as, ident)",
            NonTerminals::__Group48Question49 => "(kw_as, ident)?",
            NonTerminals::_JoinClausePlus50 => "JoinClause+",
            NonTerminals::_JoinClauseStar51 => "JoinClause*",
            NonTerminals::_ExprSepPlus52 => "$sep(Expr, comma, +)",
            NonTerminals::_OrderItemSepPlus53 => "$sep(OrderItem, comma, +)",
            NonTerminals::_OrderDirQuestion54 => "OrderDir?",
            NonTerminals::_Group55 => "(kw_offset, int_lit)",
            NonTerminals::__Group55Question56 => "(kw_offset, int_lit)?",
            NonTerminals::_identSepPlus57 => "$sep(ident, comma, +)",
            NonTerminals::_Group58 => "(lparen, $sep(ident, comma, +), rparen)",
            NonTerminals::__Group58Question59 => {
                "(lparen, $sep(ident, comma, +), rparen)?"
            }
            NonTerminals::_ValueRowSepPlus60 => "$sep(ValueRow, comma, +)",
            NonTerminals::_AssignItemSepPlus61 => "$sep(AssignItem, comma, +)",
            NonTerminals::_ColDefSepPlus62 => "$sep(ColDef, comma, +)",
            NonTerminals::_ColConstraintPlus63 => "ColConstraint+",
            NonTerminals::_ColConstraintStar64 => "ColConstraint*",
            NonTerminals::_kw_uniqueQuestion65 => "kw_unique?",
            NonTerminals::_FnParamSepPlus66 => "$sep(FnParam, comma, +)",
            NonTerminals::_FnParamSepStar67 => "$sep(FnParam, comma, *)",
            NonTerminals::_Group68 => "(arrow, TypeExpr)",
            NonTerminals::__Group68Question69 => "(arrow, TypeExpr)?",
            NonTerminals::_kw_mutQuestion70 => "kw_mut?",
            NonTerminals::_StructFieldSepPlus71 => "$sep(StructField, comma, +)",
            NonTerminals::_StructFieldSepStar72 => "$sep(StructField, comma, *)",
            NonTerminals::_EnumVariantSepPlus73 => "$sep(EnumVariant, comma, +)",
            NonTerminals::_TypeExprSepPlus74 => "$sep(TypeExpr, comma, +)",
            NonTerminals::_Group75 => "(lparen, $sep(TypeExpr, comma, +), rparen)",
            NonTerminals::__Group75Question76 => {
                "(lparen, $sep(TypeExpr, comma, +), rparen)?"
            }
            NonTerminals::_StmtPlus77 => "Stmt+",
            NonTerminals::_StmtStar78 => "Stmt*",
            NonTerminals::_Group79 => "(colon, TypeExpr)",
            NonTerminals::__Group79Question80 => "(colon, TypeExpr)?",
            NonTerminals::_Group81 => "(kw_else, Block)",
            NonTerminals::__Group81Question82 => "(kw_else, Block)?",
            NonTerminals::_MatchArmSepPlus83 => "$sep(MatchArm, comma, +)",
            NonTerminals::_ExprQuestion84 => "Expr?",
            NonTerminals::_kw_notQuestion85 => "kw_not?",
            NonTerminals::_WhenBranchPlus86 => "WhenBranch+",
            NonTerminals::_Group87 => "(kw_else, Expr)",
            NonTerminals::__Group87Question88 => "(kw_else, Expr)?",
            NonTerminals::_ExprSepStar89 => "$sep(Expr, comma, *)",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Script => None,
            NonTerminals::TopItem => None,
            NonTerminals::SelectStmt => None,
            NonTerminals::ProjItem => None,
            NonTerminals::FromClause => None,
            NonTerminals::TableRef => None,
            NonTerminals::JoinClause => None,
            NonTerminals::JoinKind => None,
            NonTerminals::WhereClause => None,
            NonTerminals::GroupClause => None,
            NonTerminals::HavingClause => None,
            NonTerminals::OrderClause => None,
            NonTerminals::OrderItem => None,
            NonTerminals::OrderDir => None,
            NonTerminals::LimitClause => None,
            NonTerminals::InsertStmt => None,
            NonTerminals::ValueRow => None,
            NonTerminals::UpdateStmt => None,
            NonTerminals::AssignItem => None,
            NonTerminals::DeleteStmt => None,
            NonTerminals::CreateTableStmt => None,
            NonTerminals::ColDef => None,
            NonTerminals::ColConstraint => None,
            NonTerminals::CreateIndexStmt => None,
            NonTerminals::FnDecl => None,
            NonTerminals::FnParam => None,
            NonTerminals::StructDecl => None,
            NonTerminals::StructField => None,
            NonTerminals::EnumDecl => None,
            NonTerminals::EnumVariant => None,
            NonTerminals::TypeExpr => None,
            NonTerminals::Block => None,
            NonTerminals::Stmt => None,
            NonTerminals::MatchArm => None,
            NonTerminals::Pattern => None,
            NonTerminals::Expr => None,
            NonTerminals::WhenBranch => None,
            NonTerminals::PostfixExpr => None,
            NonTerminals::Atom => None,
            NonTerminals::_TopItemPlus39 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_kw_distinctQuestion40 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ProjItemSepPlus41 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_FromClauseQuestion42 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_WhereClauseQuestion43 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_GroupClauseQuestion44 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_HavingClauseQuestion45 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_OrderClauseQuestion46 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_LimitClauseQuestion47 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group48 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group48Question49 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_JoinClausePlus50 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_JoinClauseStar51 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_ExprSepPlus52 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_OrderItemSepPlus53 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_OrderDirQuestion54 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group55 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group55Question56 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_identSepPlus57 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_Group58 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group58Question59 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ValueRowSepPlus60 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_AssignItemSepPlus61 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ColDefSepPlus62 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ColConstraintPlus63 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ColConstraintStar64 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_kw_uniqueQuestion65 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_FnParamSepPlus66 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_FnParamSepStar67 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group68 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group68Question69 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_kw_mutQuestion70 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_StructFieldSepPlus71 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_StructFieldSepStar72 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_EnumVariantSepPlus73 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TypeExprSepPlus74 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_Group75 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group75Question76 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_StmtPlus77 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_StmtStar78 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group79 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group79Question80 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group81 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group81Question82 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_MatchArmSepPlus83 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ExprQuestion84 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_kw_notQuestion85 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_WhenBranchPlus86 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_Group87 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group87Question88 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ExprSepStar89 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::Augmented => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Augmented)
            }
        }
    }
    fn to_usize(&self) -> usize {
        *self as usize
    }
}
/// enum for each non-terminal and terminal symbol, that actually hold data
#[rustfmt::skip]
#[allow(unused_braces, unused_parens, non_snake_case, non_camel_case_types)]
#[doc(hidden)]
#[derive(Clone)]
pub enum __RustyLRData<
    __RustyLRData0,
    __RustyLRData1,
    __RustyLRData2,
    __RustyLRData3,
    __RustyLRData4,
    __RustyLRData5,
    __RustyLRData6,
    __RustyLRData7,
> {
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    __variant2(__RustyLRData2),
    __variant3(__RustyLRData3),
    __variant4(__RustyLRData4),
    __variant5(__RustyLRData5),
    __variant6(__RustyLRData6),
    __variant7(__RustyLRData7),
    Empty,
}
pub type Data = __RustyLRData<
    DslToken,
    u64,
    Vec<u64>,
    Option<DslToken>,
    Option<u64>,
    Vec<DslToken>,
    Option<Vec<DslToken>>,
    Option<Vec<u64>>,
>;
impl ::std::fmt::Debug for Data {
    fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
        match self {
            Self::__terminals(..) => f.write_str(stringify!(__terminals)),
            Self::__variant1(..) => f.write_str(stringify!(__variant1)),
            Self::__variant2(..) => f.write_str(stringify!(__variant2)),
            Self::__variant3(..) => f.write_str(stringify!(__variant3)),
            Self::__variant4(..) => f.write_str(stringify!(__variant4)),
            Self::__variant5(..) => f.write_str(stringify!(__variant5)),
            Self::__variant6(..) => f.write_str(stringify!(__variant6)),
            Self::__variant7(..) => f.write_str(stringify!(__variant7)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct ScriptExtracter;
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data> for ScriptExtracter {
    type StartType = u64;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: Data) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            Data::__variant1(val) => Some(val),
            _ => None,
        }
    }
}
#[rustfmt::skip]
#[allow(
    unused_braces,
    unused_parens,
    unused_variables,
    non_snake_case,
    unused_mut,
    dead_code,
    unreachable_patterns
)]
impl Data {
    ///Script -> TopItem+
    #[inline]
    fn reduce_Script_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            items.into_iter().fold(0u64, |acc, v| acc.wrapping_mul(31).wrapping_add(v))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> SelectStmt semi
    #[inline]
    fn reduce_TopItem_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut q = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { q.wrapping_add(11) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> InsertStmt semi
    #[inline]
    fn reduce_TopItem_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut ins = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { ins.wrapping_add(13) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> UpdateStmt semi
    #[inline]
    fn reduce_TopItem_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut upd = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { upd.wrapping_add(17) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> DeleteStmt semi
    #[inline]
    fn reduce_TopItem_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut del = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { del.wrapping_add(19) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> CreateTableStmt semi
    #[inline]
    fn reduce_TopItem_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut ddl = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { ddl.wrapping_add(23) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> CreateIndexStmt semi
    #[inline]
    fn reduce_TopItem_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut idx = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { idx.wrapping_add(29) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> FnDecl
    #[inline]
    fn reduce_TopItem_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut f = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { f.wrapping_add(31) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> StructDecl
    #[inline]
    fn reduce_TopItem_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut s = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { s.wrapping_add(37) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> EnumDecl
    #[inline]
    fn reduce_TopItem_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { e.wrapping_add(41) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///SelectStmt -> kw_select kw_distinct? $sep(ProjItem, comma, +) FromClause? WhereClause? GroupClause? HavingClause? OrderClause? LimitClause?
    #[inline]
    fn reduce_SelectStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 9);
        }
        let mut limit_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut order_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut having_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut group_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut where_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut from_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut projs = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let mut dist = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let p = projs.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (dist.is_some() as u64)
                .wrapping_add(p)
                .wrapping_add(from_c.unwrap_or(0))
                .wrapping_add(where_c.unwrap_or(0))
                .wrapping_add(group_c.unwrap_or(0))
                .wrapping_add(having_c.unwrap_or(0))
                .wrapping_add(order_c.unwrap_or(0))
                .wrapping_add(limit_c.unwrap_or(0))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ProjItem -> star
    #[inline]
    fn reduce_ProjItem_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { 1 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ProjItem -> Expr (kw_as, ident)?
    #[inline]
    fn reduce_ProjItem_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut alias = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let a = match alias {
                Some(DslToken::Ident(id)) => id as u64,
                _ => 0,
            };
            e.wrapping_add(a)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///FromClause -> kw_from TableRef JoinClause*
    #[inline]
    fn reduce_FromClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut joins = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { joins.into_iter().fold(tbl, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TableRef -> ident (kw_as, ident)?
    #[inline]
    fn reduce_TableRef_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut alias = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let a = match alias {
                Some(DslToken::Ident(aid)) => aid as u64,
                _ => 0,
            };
            (id as u64).wrapping_add(a)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TableRef -> lparen SelectStmt rparen kw_as ident
    #[inline]
    fn reduce_TableRef_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut alias = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut sub = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(aid) = alias else { unreachable!() };
            sub.wrapping_add(aid as u64)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinClause -> JoinKind TableRef kw_on Expr
    #[inline]
    fn reduce_JoinClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut kind = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { kind.wrapping_add(tbl).wrapping_add(cond) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_join
    #[inline]
    fn reduce_JoinKind_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { 1 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_inner kw_join
    #[inline]
    fn reduce_JoinKind_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 2 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_left kw_join
    #[inline]
    fn reduce_JoinKind_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 3 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_left kw_outer kw_join
    #[inline]
    fn reduce_JoinKind_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = { 4 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_right kw_join
    #[inline]
    fn reduce_JoinKind_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 5 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_right kw_outer kw_join
    #[inline]
    fn reduce_JoinKind_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = { 6 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WhereClause -> kw_where Expr
    #[inline]
    fn reduce_WhereClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { cond.wrapping_add(101) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///GroupClause -> kw_group kw_by $sep(Expr, comma, +)
    #[inline]
    fn reduce_GroupClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut cols = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { cols.into_iter().fold(202u64, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///HavingClause -> kw_having Expr
    #[inline]
    fn reduce_HavingClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { cond.wrapping_add(303) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderClause -> kw_order kw_by $sep(OrderItem, comma, +)
    #[inline]
    fn reduce_OrderClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { items.into_iter().fold(404u64, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderItem -> Expr OrderDir?
    #[inline]
    fn reduce_OrderItem_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut dir = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { e.wrapping_add(dir.unwrap_or(0)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderDir -> kw_asc
    #[inline]
    fn reduce_OrderDir_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { 1 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderDir -> kw_desc
    #[inline]
    fn reduce_OrderDir_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { 2 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LimitClause -> kw_limit int_lit (kw_offset, int_lit)?
    #[inline]
    fn reduce_LimitClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut off = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let mut lim = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Int(l) = lim else { unreachable!() };
            let o = match off {
                Some(DslToken::Int(v)) => v,
                _ => 0,
            };
            l.wrapping_add(o)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///InsertStmt -> kw_insert kw_into ident (lparen, $sep(ident, comma, +), rparen)? kw_values $sep(ValueRow, comma, +)
    #[inline]
    fn reduce_InsertStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        let mut rows = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut cols = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            let DslToken::Ident(id) = tbl else { unreachable!() };
            let c = cols.map_or(0u64, |v| v.len() as u64);
            let r = rows.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(c).wrapping_add(r)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ValueRow -> lparen $sep(Expr, comma, +) rparen
    #[inline]
    fn reduce_ValueRow_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut vals = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { vals.into_iter().fold(0u64, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///UpdateStmt -> kw_update ident kw_set $sep(AssignItem, comma, +) WhereClause?
    #[inline]
    fn reduce_UpdateStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut w = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut assigns = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = tbl else { unreachable!() };
            let a = assigns.into_iter().fold(0u64, |x, y| x.wrapping_add(y));
            (id as u64).wrapping_add(a).wrapping_add(w.unwrap_or(0))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///AssignItem -> ident eq Expr
    #[inline]
    fn reduce_AssignItem_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut val = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut col = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = col else { unreachable!() };
            (id as u64).wrapping_add(val)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///DeleteStmt -> kw_delete kw_from ident WhereClause?
    #[inline]
    fn reduce_DeleteStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut w = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            let DslToken::Ident(id) = tbl else { unreachable!() };
            (id as u64).wrapping_add(w.unwrap_or(0))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///CreateTableStmt -> kw_create kw_table ident lparen $sep(ColDef, comma, +) rparen
    #[inline]
    fn reduce_CreateTableStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        __data_stack.pop();
        let mut cols = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let c = cols.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(c)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColDef -> ident TypeExpr ColConstraint*
    #[inline]
    fn reduce_ColDef_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut cons = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let mut ty = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let c = cons.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(ty).wrapping_add(c)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint -> kw_primary kw_key
    #[inline]
    fn reduce_ColConstraint_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 1 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint -> kw_not kw_null
    #[inline]
    fn reduce_ColConstraint_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 2 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint -> kw_unique
    #[inline]
    fn reduce_ColConstraint_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { 3 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint -> kw_default Expr
    #[inline]
    fn reduce_ColConstraint_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { e.wrapping_add(4) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///CreateIndexStmt -> kw_create kw_unique? kw_index ident kw_on ident lparen $sep(ident, comma, +) rparen
    #[inline]
    fn reduce_CreateIndexStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 9);
        }
        __data_stack.pop();
        let mut cols = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut u = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(nid) = name else { unreachable!() };
            let DslToken::Ident(tid) = tbl else { unreachable!() };
            (u.is_some() as u64)
                .wrapping_add(nid as u64)
                .wrapping_add(tid as u64)
                .wrapping_add(cols.len() as u64)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///FnDecl -> kw_fn ident lparen $sep(FnParam, comma, *) rparen (arrow, TypeExpr)? Block
    #[inline]
    fn reduce_FnDecl_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        let mut body = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut ret = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut params = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let p = params.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(p).wrapping_add(ret.unwrap_or(0)).wrapping_add(body)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///FnParam -> kw_mut? ident colon TypeExpr
    #[inline]
    fn reduce_FnParam_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut ty = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let mut m = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            (m.is_some() as u64).wrapping_add(id as u64).wrapping_add(ty)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///StructDecl -> kw_struct ident lbrace $sep(StructField, comma, *) rbrace
    #[inline]
    fn reduce_StructDecl_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.pop();
        let mut fields = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let f = fields.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(f)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///StructField -> ident colon TypeExpr
    #[inline]
    fn reduce_StructField_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut ty = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            (id as u64).wrapping_add(ty)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///EnumDecl -> kw_enum ident lbrace $sep(EnumVariant, comma, +) rbrace
    #[inline]
    fn reduce_EnumDecl_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.pop();
        let mut vars = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let v = vars.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(v)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///EnumVariant -> ident (lparen, $sep(TypeExpr, comma, +), rparen)?
    #[inline]
    fn reduce_EnumVariant_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut payload = match __data_stack.pop().unwrap() {
            Data::__variant7(val) => val,
            _ => unreachable!(),
        };
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let p = payload
                .map_or(0u64, |vs| vs.into_iter().fold(0u64, |a, b| a.wrapping_add(b)));
            (id as u64).wrapping_add(p)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TypeExpr -> ident
    #[inline]
    fn reduce_TypeExpr_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            id as u64
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TypeExpr -> lbracket TypeExpr semi int_lit rbracket
    #[inline]
    fn reduce_TypeExpr_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.pop();
        let mut len = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut inner = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Int(n) = len else { unreachable!() };
            inner.wrapping_add(n)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TypeExpr -> lparen $sep(TypeExpr, comma, +) rparen
    #[inline]
    fn reduce_TypeExpr_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut elems = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { elems.into_iter().fold(0u64, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Block -> lbrace Stmt* rbrace
    #[inline]
    fn reduce_Block_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut stmts = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            stmts.into_iter().fold(1u64, |a, b| a.wrapping_mul(13).wrapping_add(b))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_let kw_mut? ident (colon, TypeExpr)? eq Expr semi
    #[inline]
    fn reduce_Stmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        __data_stack.pop();
        let mut val = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut ty = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let mut m = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            (m.is_some() as u64)
                .wrapping_add(id as u64)
                .wrapping_add(ty.unwrap_or(0))
                .wrapping_add(val)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_if Expr Block (kw_else, Block)?
    #[inline]
    fn reduce_Stmt_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut else_b = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut then_b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { cond.wrapping_add(then_b).wrapping_add(else_b.unwrap_or(0)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_while Expr Block
    #[inline]
    fn reduce_Stmt_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut body = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { cond.wrapping_add(body).wrapping_add(19) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_for ident kw_in Expr Block
    #[inline]
    fn reduce_Stmt_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut body = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut iter = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut var = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = var else { unreachable!() };
            (id as u64).wrapping_add(iter).wrapping_add(body)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_match Expr lbrace $sep(MatchArm, comma, +) rbrace
    #[inline]
    fn reduce_Stmt_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.pop();
        let mut arms = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut scrut = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let a = arms.into_iter().fold(0u64, |x, y| x.wrapping_add(y));
            scrut.wrapping_add(a)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_return Expr? semi
    #[inline]
    fn reduce_Stmt_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut val = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { val.unwrap_or(0).wrapping_add(47) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> Expr semi
    #[inline]
    fn reduce_Stmt_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { e.wrapping_add(7) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MatchArm -> Pattern fat_arrow Expr
    #[inline]
    fn reduce_MatchArm_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut body = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut pat = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { pat.wrapping_add(body) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> ident
    #[inline]
    fn reduce_Pattern_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            id as u64
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> int_lit
    #[inline]
    fn reduce_Pattern_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut n = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Int(v) = n else { unreachable!() };
            v
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> Pattern pipe Pattern
    #[inline]
    fn reduce_Pattern_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut p2 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut p1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { p1.wrapping_add(p2) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr kw_or Expr
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(1) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr kw_and Expr
    #[inline]
    fn reduce_Expr_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(2) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr eqeq Expr
    #[inline]
    fn reduce_Expr_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(3) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr neq Expr
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(4) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr lt Expr
    #[inline]
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(5) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr le Expr
    #[inline]
    fn reduce_Expr_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(6) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr gt Expr
    #[inline]
    fn reduce_Expr_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(7) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr ge Expr
    #[inline]
    fn reduce_Expr_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(8) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr plus Expr
    #[inline]
    fn reduce_Expr_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr minus Expr
    #[inline]
    fn reduce_Expr_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_sub(b) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr star Expr
    #[inline]
    fn reduce_Expr_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_mul(b) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr slash Expr
    #[inline]
    fn reduce_Expr_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { if b == 0 { a } else { a / b } };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr percent Expr
    #[inline]
    fn reduce_Expr_12(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { if b == 0 { a } else { a % b } };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> kw_not Expr
    #[inline]
    fn reduce_Expr_13(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { !e };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr kw_is kw_not? kw_null
    #[inline]
    fn reduce_Expr_14(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut n = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { e.wrapping_add(n.is_some() as u64) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr kw_in lparen $sep(Expr, comma, +) rparen
    #[inline]
    fn reduce_Expr_15(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.pop();
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { items.into_iter().fold(e, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> kw_case WhenBranch+ (kw_else, Expr)? kw_end
    #[inline]
    fn reduce_Expr_16(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut els = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut whens = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            whens.into_iter().fold(els.unwrap_or(0), |a, b| a.wrapping_add(b))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> PostfixExpr
    #[inline]
    fn reduce_Expr_17(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut p = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = p;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WhenBranch -> kw_when Expr kw_then Expr
    #[inline]
    fn reduce_WhenBranch_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut v = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut c = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { c.wrapping_add(v) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PostfixExpr -> PostfixExpr dot ident
    #[inline]
    fn reduce_PostfixExpr_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut field = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = field else { unreachable!() };
            base.wrapping_mul(7).wrapping_add(id as u64)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PostfixExpr -> PostfixExpr lbracket Expr rbracket
    #[inline]
    fn reduce_PostfixExpr_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut idx = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { base.wrapping_add(idx).wrapping_add(3) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PostfixExpr -> PostfixExpr lparen $sep(Expr, comma, *) rparen
    #[inline]
    fn reduce_PostfixExpr_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut args = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { args.into_iter().fold(base, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> ident
    #[inline]
    fn reduce_Atom_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            id as u64
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> int_lit
    #[inline]
    fn reduce_Atom_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut n = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Int(v) = n else { unreachable!() };
            v
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> str_lit
    #[inline]
    fn reduce_Atom_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut s = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Str(v) = s else { unreachable!() };
            v as u64
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> kw_true
    #[inline]
    fn reduce_Atom_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { 1 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> kw_false
    #[inline]
    fn reduce_Atom_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { 0 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> kw_null
    #[inline]
    fn reduce_Atom_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { 2 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> lparen Expr rparen
    #[inline]
    fn reduce_Atom_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = e;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> lbracket $sep(Expr, comma, *) rbracket
    #[inline]
    fn reduce_Atom_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut elems = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { elems.into_iter().fold(5u64, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///kw_distinct? ->
    #[inline]
    fn reduce__kw_distinctQuestion40_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///FromClause? ->
    #[inline]
    fn reduce__FromClauseQuestion42_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WhereClause? ->
    #[inline]
    fn reduce__WhereClauseQuestion43_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///GroupClause? ->
    #[inline]
    fn reduce__GroupClauseQuestion44_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///HavingClause? ->
    #[inline]
    fn reduce__HavingClauseQuestion45_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderClause? ->
    #[inline]
    fn reduce__OrderClauseQuestion46_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LimitClause? ->
    #[inline]
    fn reduce__LimitClauseQuestion47_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_as, ident) -> kw_as ident
    #[inline]
    fn reduce__Group48_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__terminals(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_as, ident)? ->
    #[inline]
    fn reduce___Group48Question49_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinClause* -> JoinClause+
    #[inline]
    fn reduce__JoinClauseStar51_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinClause* ->
    #[inline]
    fn reduce__JoinClauseStar51_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, +) -> Expr
    #[inline]
    fn reduce__ExprSepPlus52_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
    #[inline]
    fn reduce__ExprSepPlus52_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderDir? ->
    #[inline]
    fn reduce__OrderDirQuestion54_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_offset, int_lit) -> kw_offset int_lit
    #[inline]
    fn reduce__Group55_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__terminals(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_offset, int_lit)? ->
    #[inline]
    fn reduce___Group55Question56_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(ident, comma, +) -> $sep(ident, comma, +) comma ident
    #[inline]
    fn reduce__identSepPlus57_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(ident, comma, +), rparen) -> lparen $sep(ident, comma, +) rparen
    #[inline]
    fn reduce__Group58_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(ident, comma, +), rparen)? ->
    #[inline]
    fn reduce___Group58Question59_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint* -> ColConstraint+
    #[inline]
    fn reduce__ColConstraintStar64_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint* ->
    #[inline]
    fn reduce__ColConstraintStar64_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///kw_unique? ->
    #[inline]
    fn reduce__kw_uniqueQuestion65_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(FnParam, comma, *) -> $sep(FnParam, comma, +)
    #[inline]
    fn reduce__FnParamSepStar67_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(FnParam, comma, *) ->
    #[inline]
    fn reduce__FnParamSepStar67_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(arrow, TypeExpr) -> arrow TypeExpr
    #[inline]
    fn reduce__Group68_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(arrow, TypeExpr)? ->
    #[inline]
    fn reduce___Group68Question69_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///kw_mut? ->
    #[inline]
    fn reduce__kw_mutQuestion70_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(StructField, comma, *) -> $sep(StructField, comma, +)
    #[inline]
    fn reduce__StructFieldSepStar72_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(StructField, comma, *) ->
    #[inline]
    fn reduce__StructFieldSepStar72_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(TypeExpr, comma, +) -> $sep(TypeExpr, comma, +) comma TypeExpr
    #[inline]
    fn reduce__TypeExprSepPlus74_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(TypeExpr, comma, +), rparen) -> lparen $sep(TypeExpr, comma, +) rparen
    #[inline]
    fn reduce__Group75_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(TypeExpr, comma, +), rparen)? ->
    #[inline]
    fn reduce___Group75Question76_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt* -> Stmt+
    #[inline]
    fn reduce__StmtStar78_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt* ->
    #[inline]
    fn reduce__StmtStar78_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(colon, TypeExpr) -> colon TypeExpr
    #[inline]
    fn reduce__Group79_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(colon, TypeExpr)? ->
    #[inline]
    fn reduce___Group79Question80_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Block) -> kw_else Block
    #[inline]
    fn reduce__Group81_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Block)? ->
    #[inline]
    fn reduce___Group81Question82_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr? -> Expr
    #[inline]
    fn reduce__ExprQuestion84_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr? ->
    #[inline]
    fn reduce__ExprQuestion84_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///kw_not? ->
    #[inline]
    fn reduce__kw_notQuestion85_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Expr) -> kw_else Expr
    #[inline]
    fn reduce__Group87_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Expr)? ->
    #[inline]
    fn reduce___Group87Question88_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, *) -> $sep(Expr, comma, +)
    #[inline]
    fn reduce__ExprSepStar89_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, *) ->
    #[inline]
    fn reduce__ExprSepStar89_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
}
#[rustfmt::skip]
#[allow(
    unused_braces,
    unused_parens,
    non_snake_case,
    non_camel_case_types,
    unused_variables
)]
impl ::rusty_lr::parser::semantic_value::SemanticValue for Data {
    type Term = DslToken;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = ();
    type Location = ::rusty_lr::DefaultLocation;
    const ELIDE_NOOP_LOCATION_STACK: bool = <::rusty_lr::DefaultLocation as ::rusty_lr::Location>::IS_NOOP;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(term: Self::Term) -> Self {
        Self::__terminals(term)
    }
    fn reduce_action(
        data_stack: &mut Vec<Self>,
        location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        push_data: bool,
        rule_index: usize,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), Self::ReduceActionError> {
        match rule_index {
            0usize => {
                Self::reduce_Script_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            1usize => {
                Self::reduce_TopItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_TopItem_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::reduce_TopItem_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_TopItem_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_TopItem_4(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_TopItem_5(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_TopItem_6(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            8usize => {
                Self::reduce_TopItem_7(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            9usize => {
                Self::reduce_TopItem_8(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            10usize => {
                Self::reduce_SelectStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce_ProjItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize => {
                Self::reduce_ProjItem_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce_FromClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce_TableRef_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            15usize => {
                Self::reduce_TableRef_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            16usize => {
                Self::reduce_JoinClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            17usize => {
                Self::reduce_JoinKind_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            18usize => {
                Self::reduce_JoinKind_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            19usize => {
                Self::reduce_JoinKind_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            20usize => {
                Self::reduce_JoinKind_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            21usize => {
                Self::reduce_JoinKind_4(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            22usize => {
                Self::reduce_JoinKind_5(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            23usize => {
                Self::reduce_WhereClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            24usize => {
                Self::reduce_GroupClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            25usize => {
                Self::reduce_HavingClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            26usize => {
                Self::reduce_OrderClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            27usize => {
                Self::reduce_OrderItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            28usize => {
                Self::reduce_OrderDir_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            29usize => {
                Self::reduce_OrderDir_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            30usize => {
                Self::reduce_LimitClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            31usize => {
                Self::reduce_InsertStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            32usize => {
                Self::reduce_ValueRow_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            33usize => {
                Self::reduce_UpdateStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            34usize => {
                Self::reduce_AssignItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            35usize => {
                Self::reduce_DeleteStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            36usize => {
                Self::reduce_CreateTableStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            37usize => {
                Self::reduce_ColDef_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            38usize => {
                Self::reduce_ColConstraint_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            39usize => {
                Self::reduce_ColConstraint_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            40usize => {
                Self::reduce_ColConstraint_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            41usize => {
                Self::reduce_ColConstraint_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            42usize => {
                Self::reduce_CreateIndexStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            43usize => {
                Self::reduce_FnDecl_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            44usize => {
                Self::reduce_FnParam_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            45usize => {
                Self::reduce_StructDecl_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            46usize => {
                Self::reduce_StructField_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            47usize => {
                Self::reduce_EnumDecl_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            48usize => {
                Self::reduce_EnumVariant_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            49usize => {
                Self::reduce_TypeExpr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            50usize => {
                Self::reduce_TypeExpr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            51usize => {
                Self::reduce_TypeExpr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce_Block_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            53usize => {
                Self::reduce_Stmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            54usize => {
                Self::reduce_Stmt_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            55usize => {
                Self::reduce_Stmt_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce_Stmt_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            57usize => {
                Self::reduce_Stmt_4(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            58usize => {
                Self::reduce_Stmt_5(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            59usize => {
                Self::reduce_Stmt_6(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            60usize => {
                Self::reduce_MatchArm_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            61usize => {
                Self::reduce_Pattern_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            62usize => {
                Self::reduce_Pattern_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            63usize => {
                Self::reduce_Pattern_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            64usize => {
                Self::reduce_Expr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            65usize => {
                Self::reduce_Expr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            66usize => {
                Self::reduce_Expr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            67usize => {
                Self::reduce_Expr_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            68usize => {
                Self::reduce_Expr_4(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            69usize => {
                Self::reduce_Expr_5(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            70usize => {
                Self::reduce_Expr_6(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            71usize => {
                Self::reduce_Expr_7(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            72usize => {
                Self::reduce_Expr_8(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            73usize => {
                Self::reduce_Expr_9(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            74usize => {
                Self::reduce_Expr_10(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            75usize => {
                Self::reduce_Expr_11(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            76usize => {
                Self::reduce_Expr_12(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            77usize => {
                Self::reduce_Expr_13(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            78usize => {
                Self::reduce_Expr_14(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            79usize => {
                Self::reduce_Expr_15(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            80usize => {
                Self::reduce_Expr_16(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            81usize => {
                Self::reduce_Expr_17(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            82usize => {
                Self::reduce_WhenBranch_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            83usize => {
                Self::reduce_PostfixExpr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            84usize => {
                Self::reduce_PostfixExpr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            85usize => {
                Self::reduce_PostfixExpr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            87usize => {
                Self::reduce_Atom_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            88usize => {
                Self::reduce_Atom_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            89usize => {
                Self::reduce_Atom_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            90usize => {
                Self::reduce_Atom_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            91usize => {
                Self::reduce_Atom_4(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            92usize => {
                Self::reduce_Atom_5(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            93usize => {
                Self::reduce_Atom_6(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            94usize => {
                Self::reduce_Atom_7(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            98usize => {
                Self::reduce__kw_distinctQuestion40_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            102usize => {
                Self::reduce__FromClauseQuestion42_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            104usize => {
                Self::reduce__WhereClauseQuestion43_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            106usize => {
                Self::reduce__GroupClauseQuestion44_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            108usize => {
                Self::reduce__HavingClauseQuestion45_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce__OrderClauseQuestion46_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            112usize => {
                Self::reduce__LimitClauseQuestion47_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            113usize => {
                Self::reduce__Group48_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            115usize => {
                Self::reduce___Group48Question49_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            118usize => {
                Self::reduce__JoinClauseStar51_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            119usize => {
                Self::reduce__JoinClauseStar51_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            120usize => {
                Self::reduce__ExprSepPlus52_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            121usize => {
                Self::reduce__ExprSepPlus52_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            125usize => {
                Self::reduce__OrderDirQuestion54_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            126usize => {
                Self::reduce__Group55_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            128usize => {
                Self::reduce___Group55Question56_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            130usize => {
                Self::reduce__identSepPlus57_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            131usize => {
                Self::reduce__Group58_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            133usize => {
                Self::reduce___Group58Question59_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            142usize => {
                Self::reduce__ColConstraintStar64_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            143usize => {
                Self::reduce__ColConstraintStar64_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            145usize => {
                Self::reduce__kw_uniqueQuestion65_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            148usize => {
                Self::reduce__FnParamSepStar67_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            149usize => {
                Self::reduce__FnParamSepStar67_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            150usize => {
                Self::reduce__Group68_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            152usize => {
                Self::reduce___Group68Question69_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            154usize => {
                Self::reduce__kw_mutQuestion70_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            157usize => {
                Self::reduce__StructFieldSepStar72_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            158usize => {
                Self::reduce__StructFieldSepStar72_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            162usize => {
                Self::reduce__TypeExprSepPlus74_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            163usize => {
                Self::reduce__Group75_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            165usize => {
                Self::reduce___Group75Question76_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            168usize => {
                Self::reduce__StmtStar78_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            169usize => {
                Self::reduce__StmtStar78_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            170usize => {
                Self::reduce__Group79_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            172usize => {
                Self::reduce___Group79Question80_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            173usize => {
                Self::reduce__Group81_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            175usize => {
                Self::reduce___Group81Question82_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            178usize => {
                Self::reduce__ExprQuestion84_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            179usize => {
                Self::reduce__ExprQuestion84_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            181usize => {
                Self::reduce__kw_notQuestion85_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            184usize => {
                Self::reduce__Group87_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            186usize => {
                Self::reduce___Group87Question88_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            187usize => {
                Self::reduce__ExprSepStar89_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            188usize => {
                Self::reduce__ExprSepStar89_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            _ => {
                unreachable!("Invalid Rule: {}", rule_index);
            }
        }
    }
    #[inline]
    fn fold_init(data_stack: &mut Vec<Self>, rule_index: usize) {
        match rule_index {
            95usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            97usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            99usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            101usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            103usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            105usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            107usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            109usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            111usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            114usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            116usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            122usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            124usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            127usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            129usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant5(__res));
            }
            132usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant6(__res));
            }
            134usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            136usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            138usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            140usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            144usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            146usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            151usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            153usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            155usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            159usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            161usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            164usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant2(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant7(__res));
            }
            166usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            171usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            174usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            176usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            180usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            182usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            185usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            _ => unreachable!("Invalid fold_init rule: {}", rule_index),
        }
    }
    #[inline]
    fn fold_append(data_stack: &mut Vec<Self>, rule_index: usize, pop_extra: usize) {
        match rule_index {
            96usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            100usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            117usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            123usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            135usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            137usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            139usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            141usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            147usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            156usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            160usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            167usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            177usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            183usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant2(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
    }
}
/// A lightweight parser struct that references the static parser tables and production rules.
///
/// Since this struct only holds `'static` references to shared, read-only static parser tables,
/// it is extremely cheap to instantiate, copy, or clone, and takes very little space.
#[allow(unused_braces, unused_parens, unused_variables, non_snake_case, unused_mut)]
#[derive(Clone, Copy)]
pub struct Parser;
unsafe impl ::std::marker::Send for Parser {}
unsafe impl ::std::marker::Sync for Parser {}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = DslToken;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u16;
    type ReduceRules = u8;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CHAINS: bool = true;
    const HAS_FOLDS: bool = true;
    const HAS_EMPTY_LOOP_FOLDS: bool = false;
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                static RULE_NAMES: &[u32] = &[
                    0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 3, 3, 4, 5, 5, 6, 7, 7, 7, 7, 7, 7,
                    8, 9, 10, 11, 12, 13, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 22, 22,
                    22, 23, 24, 25, 26, 27, 28, 29, 30, 30, 30, 31, 32, 32, 32, 32, 32,
                    32, 32, 33, 34, 34, 34, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35,
                    35, 35, 35, 35, 35, 35, 35, 36, 37, 37, 37, 37, 38, 38, 38, 38, 38,
                    38, 38, 38, 39, 39, 40, 40, 41, 41, 42, 42, 43, 43, 44, 44, 45, 45,
                    46, 46, 47, 47, 48, 49, 49, 50, 50, 51, 51, 52, 52, 53, 53, 54, 54,
                    55, 56, 56, 57, 57, 58, 59, 59, 60, 60, 61, 61, 62, 62, 63, 63, 64,
                    64, 65, 65, 66, 66, 67, 67, 68, 69, 69, 70, 70, 71, 71, 72, 72, 73,
                    73, 74, 74, 75, 76, 76, 77, 77, 78, 78, 79, 80, 80, 81, 82, 82, 83,
                    83, 84, 84, 85, 85, 86, 86, 87, 88, 88, 89, 89, 90,
                ];
                static RULE_LENGTHS: &[u32] = &[
                    1, 2, 2, 2, 2, 2, 2, 1, 1, 1, 9, 1, 2, 3, 2, 5, 4, 1, 2, 2, 3, 2, 3,
                    2, 3, 2, 3, 2, 1, 1, 3, 6, 3, 5, 3, 4, 6, 3, 2, 2, 1, 2, 9, 7, 4, 5,
                    3, 5, 2, 1, 5, 3, 3, 7, 4, 3, 5, 5, 3, 2, 3, 1, 1, 3, 3, 3, 3, 3, 3,
                    3, 3, 3, 3, 3, 3, 3, 3, 2, 4, 5, 4, 1, 4, 3, 4, 4, 1, 1, 1, 1, 1, 1,
                    1, 3, 3, 1, 2, 1, 0, 1, 3, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 2, 1,
                    0, 1, 2, 1, 0, 1, 3, 1, 3, 1, 0, 2, 1, 0, 1, 3, 3, 1, 0, 1, 3, 1, 3,
                    1, 3, 1, 2, 1, 0, 1, 0, 1, 3, 1, 0, 2, 1, 0, 1, 0, 1, 3, 1, 0, 1, 3,
                    1, 3, 3, 1, 0, 1, 2, 1, 0, 2, 1, 0, 2, 1, 0, 1, 3, 1, 0, 1, 0, 1, 2,
                    2, 1, 0, 1, 0, 3,
                ];
                static SHIFT_TERM_DATA: &[u32] = &[
                    2147516502, 65536, 19693587, 20152342, 22052888, 22151193, 23920683,
                    27394092, 27689005, 2147581953, 131103, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 7307343,
                    131103, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 229415, 262175, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 262175,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 229415, 327721, 360479, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 360479,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 426026, 655391, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 655391, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 720927, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 720927, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    786466, 950307, 852004, 1015845, 2555963, 1114183, 2588744, 2785353,
                    2850890, 2916427, 2981964, 1179725, 2654286, 1245263, 2719824,
                    2752593, 655391, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 852004, 1015845, 1114183,
                    2588744, 2785353, 2850890, 2916427, 2981964, 1179725, 2654286,
                    1245263, 2719824, 2752593, 884794, 917535, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 917535,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 655391, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 786466, 852004, 1015845,
                    1114183, 2588744, 2785353, 2850890, 2916427, 2981964, 1179725,
                    2654286, 1245263, 2719824, 2752593, 2148532255, 1081376, 655391,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 1179725, 2654286, 1245263, 2719824, 2752593, 655391,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 1245263, 2719824, 2752593, 655391, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    1343546, 2490430, 3932227, 917535, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 1409058, 4096035,
                    852004, 1015845, 4161607, 4456520, 4522057, 4587594, 4653131,
                    4718668, 4227149, 4390990, 4292687, 4325456, 4358225, 720927, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 852004, 1015845, 4161607, 4456520, 4522057, 4587594, 4653131,
                    4718668, 4227149, 4390990, 4292687, 4325456, 4358225, 1507362,
                    1671203, 852004, 1015845, 1736775, 2097224, 2162761, 2228298,
                    2293835, 2359372, 1802317, 2031694, 1867855, 1900624, 1966161,
                    917535, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 852004, 1015845, 1736775, 2097224,
                    2162761, 2228298, 2293835, 2359372, 1802317, 2031694, 1867855,
                    1900624, 1966161, 1605696, 917535, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 1507362, 1671203,
                    852004, 1015845, 1736775, 2097224, 2162761, 2228298, 2293835,
                    2359372, 1802317, 2031694, 1867855, 1900624, 1966161, 917535, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 1507362, 852004, 1015845, 1736775, 2097224, 2162761, 2228298,
                    2293835, 2359372, 1802317, 2031694, 1867855, 1900624, 1966161,
                    917535, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 1802317, 2031694, 1867855, 1900624,
                    1966161, 917535, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 1867855, 1900624, 1966161,
                    917535, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 917535, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 917535, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 917535, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 1867855, 1900624, 1966161,
                    917535, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 1802317, 2031694, 1867855, 1900624,
                    1966161, 917535, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 1802317, 2031694, 1867855,
                    1900624, 1966161, 917535, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 1802317, 2031694, 1867855,
                    1900624, 1966161, 917535, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 1802317, 2031694, 1867855,
                    1900624, 1966161, 917535, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 1802317, 2031694, 1867855,
                    1900624, 1966161, 2457659, 2523167, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 2523167, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 655391, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 1179725, 2654286, 1245263,
                    2719824, 2752593, 655391, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 1245263, 2719824, 2752593,
                    655391, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 655391, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 655391, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 1179725, 2654286, 1245263, 2719824, 2752593, 655391, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 1179725, 2654286, 1245263, 2719824, 2752593, 655391, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 1179725, 2654286, 1245263, 2719824, 2752593, 655391, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 1179725, 2654286, 1245263, 2719824, 2752593, 3080226,
                    3375139, 852004, 1015845, 3899455, 3211335, 3440712, 3637321,
                    3702858, 3768395, 3833932, 3276877, 3506254, 3342415, 3571792,
                    3604561, 2523167, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 852004, 1015845, 3211335,
                    3440712, 3637321, 3702858, 3768395, 3833932, 3276877, 3506254,
                    3342415, 3571792, 3604561, 3178555, 1605696, 2523167, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    3276877, 3506254, 3342415, 3571792, 3604561, 2523167, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    3342415, 3571792, 3604561, 2523167, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 2523167, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 3080226, 852004, 1015845, 3211335, 3440712, 3637321, 3702858,
                    3768395, 3833932, 3276877, 3506254, 3342415, 3571792, 3604561,
                    2523167, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 3276877, 3506254, 3342415, 3571792,
                    3604561, 2523167, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 3342415, 3571792, 3604561,
                    2523167, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 2523167, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 2523167, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 3276877, 3506254, 3342415, 3571792, 3604561, 2523167, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 3276877, 3506254, 3342415, 3571792, 3604561, 2523167, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 3276877, 3506254, 3342415, 3571792, 3604561, 2523167, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 3276877, 3506254, 3342415, 3571792, 3604561, 2151448631,
                    4030528, 720927, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 1409058, 4096035, 852004,
                    1015845, 4161607, 4456520, 4522057, 4587594, 4653131, 4718668,
                    4227149, 4390990, 4292687, 4325456, 4358225, 720927, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    1409058, 852004, 1015845, 4161607, 4456520, 4522057, 4587594,
                    4653131, 4718668, 4227149, 4390990, 4292687, 4325456, 4358225,
                    720927, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 4227149, 4390990, 4292687, 4325456,
                    4358225, 720927, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 4292687, 4325456, 4358225,
                    720927, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 720927, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 720927, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 720927, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 4292687, 4325456, 4358225,
                    720927, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 4227149, 4390990, 4292687, 4325456,
                    4358225, 720927, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 4227149, 4390990, 4292687,
                    4325456, 4358225, 720927, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 4227149, 4390990, 4292687,
                    4325456, 4358225, 720927, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 4227149, 4390990, 4292687,
                    4325456, 4358225, 720927, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 4227149, 4390990, 4292687,
                    4325456, 4358225, 4816959, 4915234, 5603363, 852004, 1015845,
                    4980807, 5275720, 5341257, 5406794, 5472331, 5537868, 5046349,
                    5210190, 5111887, 5144656, 5177425, 360479, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 852004,
                    1015845, 4980807, 5275720, 5341257, 5406794, 5472331, 5537868,
                    5046349, 5210190, 5111887, 5144656, 5177425, 360479, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    5046349, 5210190, 5111887, 5144656, 5177425, 360479, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    5111887, 5144656, 5177425, 360479, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 360479, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 360479, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 360479, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    5111887, 5144656, 5177425, 360479, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 5046349, 5210190,
                    5111887, 5144656, 5177425, 360479, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 5046349, 5210190,
                    5111887, 5144656, 5177425, 360479, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 5046349, 5210190,
                    5111887, 5144656, 5177425, 360479, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 5046349, 5210190,
                    5111887, 5144656, 5177425, 360479, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 5046349, 5210190,
                    5111887, 5144656, 5177425, 360479, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 4915234, 852004,
                    1015845, 4980807, 5275720, 5341257, 5406794, 5472331, 5537868,
                    5046349, 5210190, 5111887, 5144656, 5177425, 5701666, 6389795,
                    852004, 1015845, 6455336, 5767239, 6062152, 6127689, 6193226,
                    6258763, 6324300, 5832781, 5996622, 5898319, 5931088, 5963857,
                    262175, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 852004, 1015845, 5767239, 6062152,
                    6127689, 6193226, 6258763, 6324300, 5832781, 5996622, 5898319,
                    5931088, 5963857, 262175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 5832781, 5996622, 5898319,
                    5931088, 5963857, 262175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 5898319, 5931088, 5963857,
                    262175, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 262175, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 262175, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 262175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 5898319, 5931088, 5963857,
                    262175, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 5832781, 5996622, 5898319, 5931088,
                    5963857, 262175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 5832781, 5996622, 5898319,
                    5931088, 5963857, 262175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 5832781, 5996622, 5898319,
                    5931088, 5963857, 262175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 5832781, 5996622, 5898319,
                    5931088, 5963857, 262175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 5832781, 5996622, 5898319,
                    5931088, 5963857, 262175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 5701666, 852004, 1015845,
                    5767239, 6062152, 6127689, 6193226, 6258763, 6324300, 5832781,
                    5996622, 5898319, 5931088, 5963857, 6488095, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 6488095,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 6553634, 7241763, 852004, 1015845, 6619207, 6914120,
                    6979657, 7045194, 7110731, 7176268, 6684749, 6848590, 6750287,
                    6783056, 6815825, 6488095, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 852004, 1015845,
                    6619207, 6914120, 6979657, 7045194, 7110731, 7176268, 6684749,
                    6848590, 6750287, 6783056, 6815825, 6488095, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 6684749,
                    6848590, 6750287, 6783056, 6815825, 6488095, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 6750287,
                    6783056, 6815825, 6488095, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 6488095, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 6488095, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 6488095, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    6750287, 6783056, 6815825, 6488095, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 6684749, 6848590,
                    6750287, 6783056, 6815825, 6488095, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 6684749, 6848590,
                    6750287, 6783056, 6815825, 6488095, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 6684749, 6848590,
                    6750287, 6783056, 6815825, 6488095, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 6684749, 6848590,
                    6750287, 6783056, 6815825, 6488095, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 6684749, 6848590,
                    6750287, 6783056, 6815825, 6488095, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 6553634, 852004,
                    1015845, 6619207, 6914120, 6979657, 7045194, 7110731, 7176268,
                    6684749, 6848590, 6750287, 6783056, 6815825, 7372818, 7438370,
                    8126499, 852004, 1015845, 7503943, 7798856, 7864393, 7929930,
                    7995467, 8061004, 7569485, 7733326, 7635023, 7667792, 7700561,
                    2154889271, 131103, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 852004, 1015845, 7503943,
                    7798856, 7864393, 7929930, 7995467, 8061004, 7569485, 7733326,
                    7635023, 7667792, 7700561, 131103, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 7569485, 7733326,
                    7635023, 7667792, 7700561, 131103, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 7635023, 7667792,
                    7700561, 131103, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 131103, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    131103, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 131103, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 7635023, 7667792,
                    7700561, 131103, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 7569485, 7733326, 7635023,
                    7667792, 7700561, 131103, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 7569485, 7733326, 7635023,
                    7667792, 7700561, 131103, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 7569485, 7733326, 7635023,
                    7667792, 7700561, 131103, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 7569485, 7733326, 7635023,
                    7667792, 7700561, 131103, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 7569485, 7733326, 7635023,
                    7667792, 7700561, 131103, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 7438370, 852004, 1015845,
                    7503943, 7798856, 7864393, 7929930, 7995467, 8061004, 7569485,
                    7733326, 7635023, 7667792, 7700561, 8257538, 15892544, 2155774007,
                    8355898, 7372818, 8388608, 2155905025, 8454175, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    7307343, 8454175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 7372818, 8519714, 9207843,
                    852004, 1015845, 8585287, 8880200, 8945737, 9011274, 9076811,
                    9142348, 8650829, 8814670, 8716367, 8749136, 8781905, 8454175,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 852004, 1015845, 8585287, 8880200, 8945737, 9011274,
                    9076811, 9142348, 8650829, 8814670, 8716367, 8749136, 8781905,
                    8454175, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 8650829, 8814670, 8716367, 8749136,
                    8781905, 8454175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 8716367, 8749136, 8781905,
                    8454175, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 8454175, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 8454175, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 8454175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 8716367, 8749136, 8781905,
                    8454175, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 8650829, 8814670, 8716367, 8749136,
                    8781905, 8454175, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 8650829, 8814670, 8716367,
                    8749136, 8781905, 8454175, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 8650829, 8814670,
                    8716367, 8749136, 8781905, 8454175, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 8650829, 8814670,
                    8716367, 8749136, 8781905, 8454175, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 8650829, 8814670,
                    8716367, 8749136, 8781905, 8454175, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 8519714, 852004,
                    1015845, 8585287, 8880200, 8945737, 9011274, 9076811, 9142348,
                    8650829, 8814670, 8716367, 8749136, 8781905, 9306114, 10780736,
                    2155774007, 8355898, 9437188, 9469957, 9535494, 9666567, 9502724,
                    9568260, 9601032, 9633796, 9699332, 9732104, 9764868, 2155774007,
                    8355898, 9863177, 9895967, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 9895967, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 9961506, 10649635, 852004, 1015845, 10027079, 10321992,
                    10387529, 10453066, 10518603, 10584140, 10092621, 10256462, 10158159,
                    10190928, 10223697, 9895967, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 852004, 1015845,
                    10027079, 10321992, 10387529, 10453066, 10518603, 10584140, 10092621,
                    10256462, 10158159, 10190928, 10223697, 9895967, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    10092621, 10256462, 10158159, 10190928, 10223697, 9895967, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 10158159, 10190928, 10223697, 9895967, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    9895967, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 9895967, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 9895967, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 10158159, 10190928, 10223697, 9895967, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    10092621, 10256462, 10158159, 10190928, 10223697, 9895967, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 10092621, 10256462, 10158159, 10190928, 10223697, 9895967,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 10092621, 10256462, 10158159, 10190928, 10223697,
                    9895967, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 10092621, 10256462, 10158159, 10190928,
                    10223697, 9895967, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 10092621, 10256462, 10158159,
                    10190928, 10223697, 9895967, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 9961506, 852004,
                    1015845, 10027079, 10321992, 10387529, 10453066, 10518603, 10584140,
                    10092621, 10256462, 10158159, 10190928, 10223697, 9437188, 9469957,
                    9535494, 9666567, 8454175, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 7307343,
                    10846211, 10879007, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 10879007, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    10944546, 11632675, 852004, 1015845, 11010119, 11305032, 11370569,
                    11436106, 11501643, 11567180, 11075661, 11239502, 11141199, 11173968,
                    11206737, 10879007, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 852004, 1015845, 11010119,
                    11305032, 11370569, 11436106, 11501643, 11567180, 11075661, 11239502,
                    11141199, 11173968, 11206737, 10879007, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 11075661,
                    11239502, 11141199, 11173968, 11206737, 10879007, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    11141199, 11173968, 11206737, 10879007, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 10879007,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 10879007, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 10879007, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    11141199, 11173968, 11206737, 10879007, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 11075661,
                    11239502, 11141199, 11173968, 11206737, 10879007, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    11075661, 11239502, 11141199, 11173968, 11206737, 10879007, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 11075661, 11239502, 11141199, 11173968, 11206737, 10879007,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 11075661, 11239502, 11141199, 11173968, 11206737,
                    10879007, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 11075661, 11239502, 11141199, 11173968,
                    11206737, 10879007, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 10944546, 852004, 1015845,
                    11010119, 11305032, 11370569, 11436106, 11501643, 11567180, 11075661,
                    11239502, 11141199, 11173968, 11206737, 11730954, 11763723, 11796511,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 11796511, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 11862050, 12550179, 852004,
                    1015845, 11927623, 12222536, 12288073, 12353610, 12419147, 12484684,
                    11993165, 12157006, 12058703, 12091472, 12124241, 11796511, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 852004, 1015845, 11927623, 12222536, 12288073, 12353610,
                    12419147, 12484684, 11993165, 12157006, 12058703, 12091472, 12124241,
                    11796511, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 11993165, 12157006, 12058703, 12091472,
                    12124241, 11796511, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 12058703, 12091472, 12124241,
                    11796511, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 11796511, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 11796511, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 11796511, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 12058703, 12091472, 12124241,
                    11796511, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 11993165, 12157006, 12058703, 12091472,
                    12124241, 11796511, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 11993165, 12157006, 12058703,
                    12091472, 12124241, 11796511, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 11993165,
                    12157006, 12058703, 12091472, 12124241, 11796511, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    11993165, 12157006, 12058703, 12091472, 12124241, 11796511, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 11993165, 12157006, 12058703, 12091472, 12124241, 11796511,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 11862050, 852004, 1015845, 11927623, 12222536,
                    12288073, 12353610, 12419147, 12484684, 11993165, 12157006, 12058703,
                    12091472, 12124241, 12648512, 11796511, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 11862050,
                    12550179, 852004, 1015845, 11927623, 12222536, 12288073, 12353610,
                    12419147, 12484684, 11993165, 12157006, 12058703, 12091472, 12124241,
                    12746764, 12779551, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 12779551, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    12845090, 13533219, 852004, 1015845, 12910663, 13205576, 13271113,
                    13336650, 13402187, 13467724, 12976205, 13140046, 13041743, 13074512,
                    13107281, 12779551, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 852004, 1015845, 12910663,
                    13205576, 13271113, 13336650, 13402187, 13467724, 12976205, 13140046,
                    13041743, 13074512, 13107281, 12779551, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 12976205,
                    13140046, 13041743, 13074512, 13107281, 12779551, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    13041743, 13074512, 13107281, 12779551, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 12779551,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 12779551, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 12779551, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    13041743, 13074512, 13107281, 12779551, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 12976205,
                    13140046, 13041743, 13074512, 13107281, 12779551, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    12976205, 13140046, 13041743, 13074512, 13107281, 12779551, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 12976205, 13140046, 13041743, 13074512, 13107281, 12779551,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 12976205, 13140046, 13041743, 13074512, 13107281,
                    12779551, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 12976205, 13140046, 13041743, 13074512,
                    13107281, 12779551, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 12845090, 852004, 1015845,
                    12910663, 13205576, 13271113, 13336650, 13402187, 13467724, 12976205,
                    13140046, 13041743, 13074512, 13107281, 13631501, 13664267, 13697055,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 13697055, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 13762574, 13795343, 13828130,
                    14516259, 852004, 1015845, 13893703, 14188616, 14254153, 14319690,
                    14385227, 14450764, 13959245, 14123086, 14024783, 14057552, 14090321,
                    13697055, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 852004, 1015845, 13893703, 14188616,
                    14254153, 14319690, 14385227, 14450764, 13959245, 14123086, 14024783,
                    14057552, 14090321, 13697055, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 13959245,
                    14123086, 14024783, 14057552, 14090321, 13697055, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    14024783, 14057552, 14090321, 13697055, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 13697055,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 13697055, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 13697055, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    14024783, 14057552, 14090321, 13697055, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 13959245,
                    14123086, 14024783, 14057552, 14090321, 13697055, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    13959245, 14123086, 14024783, 14057552, 14090321, 13697055, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 13959245, 14123086, 14024783, 14057552, 14090321, 13697055,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 13959245, 14123086, 14024783, 14057552, 14090321,
                    13697055, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 13959245, 14123086, 14024783, 14057552,
                    14090321, 13697055, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 13828130, 852004, 1015845,
                    13893703, 14188616, 14254153, 14319690, 14385227, 14450764, 13959245,
                    14123086, 14024783, 14057552, 14090321, 14647360, 13697055, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 14712848, 2162229304, 14778385, 2162294840, 9437188, 9469957,
                    9535494, 9666567, 2155774007, 8355898, 15007753, 15040543, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 15040543, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 15106082, 15794211, 852004,
                    1015845, 15171655, 15466568, 15532105, 15597642, 15663179, 15728716,
                    15237197, 15401038, 15302735, 15335504, 15368273, 15040543, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 852004, 1015845, 15171655, 15466568, 15532105, 15597642,
                    15663179, 15728716, 15237197, 15401038, 15302735, 15335504, 15368273,
                    15040543, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 15237197, 15401038, 15302735, 15335504,
                    15368273, 15040543, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 15302735, 15335504, 15368273,
                    15040543, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 15040543, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 15040543, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 15040543, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 15302735, 15335504, 15368273,
                    15040543, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 15237197, 15401038, 15302735, 15335504,
                    15368273, 15040543, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 15237197, 15401038, 15302735,
                    15335504, 15368273, 15040543, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 15237197,
                    15401038, 15302735, 15335504, 15368273, 15040543, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    15237197, 15401038, 15302735, 15335504, 15368273, 15040543, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 15237197, 15401038, 15302735, 15335504, 15368273, 15040543,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 15106082, 852004, 1015845, 15171655, 15466568,
                    15532105, 15597642, 15663179, 15728716, 15237197, 15401038, 15302735,
                    15335504, 15368273, 9437188, 9469957, 9535494, 9666567, 131103,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 7307343, 15958019, 15990815, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 15990815,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 16056354, 16744483, 852004, 1015845, 16121927,
                    16416840, 16482377, 16547914, 16613451, 16678988, 16187469, 16351310,
                    16253007, 16285776, 16318545, 15990815, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 852004,
                    1015845, 16121927, 16416840, 16482377, 16547914, 16613451, 16678988,
                    16187469, 16351310, 16253007, 16285776, 16318545, 15990815, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 16187469, 16351310, 16253007, 16285776, 16318545, 15990815,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 16253007, 16285776, 16318545, 15990815, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 15990815, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 15990815, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    15990815, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 16253007, 16285776, 16318545, 15990815,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 16187469, 16351310, 16253007, 16285776, 16318545,
                    15990815, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 16187469, 16351310, 16253007, 16285776,
                    16318545, 15990815, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 16187469, 16351310, 16253007,
                    16285776, 16318545, 15990815, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 16187469,
                    16351310, 16253007, 16285776, 16318545, 15990815, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    16187469, 16351310, 16253007, 16285776, 16318545, 15990815, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 16056354, 852004, 1015845, 16121927, 16416840, 16482377,
                    16547914, 16613451, 16678988, 16187469, 16351310, 16253007, 16285776,
                    16318545, 16842762, 16875531, 16908319, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 16908319,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 16973858, 17661987, 852004, 1015845, 17039431,
                    17334344, 17399881, 17465418, 17530955, 17596492, 17104973, 17268814,
                    17170511, 17203280, 17236049, 16908319, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 852004,
                    1015845, 17039431, 17334344, 17399881, 17465418, 17530955, 17596492,
                    17104973, 17268814, 17170511, 17203280, 17236049, 16908319, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 17104973, 17268814, 17170511, 17203280, 17236049, 16908319,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 17170511, 17203280, 17236049, 16908319, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 16908319, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 16908319, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    16908319, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 17170511, 17203280, 17236049, 16908319,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 17104973, 17268814, 17170511, 17203280, 17236049,
                    16908319, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 17104973, 17268814, 17170511, 17203280,
                    17236049, 16908319, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 17104973, 17268814, 17170511,
                    17203280, 17236049, 16908319, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 17104973,
                    17268814, 17170511, 17203280, 17236049, 16908319, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    17104973, 17268814, 17170511, 17203280, 17236049, 16908319, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 16973858, 852004, 1015845, 17039431, 17334344, 17399881,
                    17465418, 17530955, 17596492, 17104973, 17268814, 17170511, 17203280,
                    17236049, 17760320, 16908319, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 16973858,
                    17661987, 852004, 1015845, 17039431, 17334344, 17399881, 17465418,
                    17530955, 17596492, 17104973, 17268814, 17170511, 17203280, 17236049,
                    17858572, 17891359, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 17891359, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    17956898, 18645027, 852004, 1015845, 18022471, 18317384, 18382921,
                    18448458, 18513995, 18579532, 18088013, 18251854, 18153551, 18186320,
                    18219089, 17891359, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 852004, 1015845, 18022471,
                    18317384, 18382921, 18448458, 18513995, 18579532, 18088013, 18251854,
                    18153551, 18186320, 18219089, 17891359, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 18088013,
                    18251854, 18153551, 18186320, 18219089, 17891359, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    18153551, 18186320, 18219089, 17891359, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 17891359,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 17891359, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 17891359, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    18153551, 18186320, 18219089, 17891359, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 18088013,
                    18251854, 18153551, 18186320, 18219089, 17891359, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    18088013, 18251854, 18153551, 18186320, 18219089, 17891359, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 18088013, 18251854, 18153551, 18186320, 18219089, 17891359,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 18088013, 18251854, 18153551, 18186320, 18219089,
                    17891359, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 18088013, 18251854, 18153551, 18186320,
                    18219089, 17891359, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 17956898, 852004, 1015845,
                    18022471, 18317384, 18382921, 18448458, 18513995, 18579532, 18088013,
                    18251854, 18153551, 18186320, 18219089, 18743309, 18776075, 18808863,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 18808863, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 13762574, 13795343, 18874402,
                    19562531, 852004, 1015845, 18939975, 19234888, 19300425, 19365962,
                    19431499, 19497036, 19005517, 19169358, 19071055, 19103824, 19136593,
                    18808863, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 852004, 1015845, 18939975, 19234888,
                    19300425, 19365962, 19431499, 19497036, 19005517, 19169358, 19071055,
                    19103824, 19136593, 18808863, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 19005517,
                    19169358, 19071055, 19103824, 19136593, 18808863, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    19071055, 19103824, 19136593, 18808863, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 18808863,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 18808863, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 18808863, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    19071055, 19103824, 19136593, 18808863, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 19005517,
                    19169358, 19071055, 19103824, 19136593, 18808863, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    19005517, 19169358, 19071055, 19103824, 19136593, 18808863, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 19005517, 19169358, 19071055, 19103824, 19136593, 18808863,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 19005517, 19169358, 19071055, 19103824, 19136593,
                    18808863, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 19005517, 19169358, 19071055, 19103824,
                    19136593, 18808863, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 18874402, 852004, 1015845,
                    18939975, 19234888, 19300425, 19365962, 19431499, 19497036, 19005517,
                    19169358, 19071055, 19103824, 19136593, 19660864, 18808863, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 19759162, 2167275575, 19824699, 19857472, 2167373879,
                    19955733, 19988538, 917535, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 20054075,
                    1605696, 20119616, 19988538, 2167701559, 20250694, 20283423, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 20283423, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 20348962, 21037091, 852004,
                    1015845, 20414535, 20709448, 20774985, 20840522, 20906059, 20971596,
                    20480077, 20643918, 20545615, 20578384, 20611153, 20283423, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 852004, 1015845, 20414535, 20709448, 20774985, 20840522,
                    20906059, 20971596, 20480077, 20643918, 20545615, 20578384, 20611153,
                    20283423, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 20480077, 20643918, 20545615, 20578384,
                    20611153, 20283423, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 20545615, 20578384, 20611153,
                    20283423, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 20283423, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 20283423, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 20283423, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 20545615, 20578384, 20611153,
                    20283423, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 20480077, 20643918, 20545615, 20578384,
                    20611153, 20283423, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 20480077, 20643918, 20545615,
                    20578384, 20611153, 20283423, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 20480077,
                    20643918, 20545615, 20578384, 20611153, 20283423, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    20480077, 20643918, 20545615, 20578384, 20611153, 20283423, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 20480077, 20643918, 20545615, 20578384, 20611153, 20283423,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 20348962, 852004, 1015845, 20414535, 20709448,
                    20774985, 20840522, 20906059, 20971596, 20480077, 20643918, 20545615,
                    20578384, 20611153, 21135363, 21987392, 21168159, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    21168159, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 21233698, 21921827, 852004, 1015845,
                    21299271, 21594184, 21659721, 21725258, 21790795, 21856332, 21364813,
                    21528654, 21430351, 21463120, 21495889, 21168159, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    852004, 1015845, 21299271, 21594184, 21659721, 21725258, 21790795,
                    21856332, 21364813, 21528654, 21430351, 21463120, 21495889, 21168159,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 21364813, 21528654, 21430351, 21463120, 21495889,
                    21168159, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 21430351, 21463120, 21495889, 21168159,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 21168159, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 21168159, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    21168159, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 21430351, 21463120, 21495889, 21168159,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 21364813, 21528654, 21430351, 21463120, 21495889,
                    21168159, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 21364813, 21528654, 21430351, 21463120,
                    21495889, 21168159, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 21364813, 21528654, 21430351,
                    21463120, 21495889, 21168159, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 21364813,
                    21528654, 21430351, 21463120, 21495889, 21168159, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    21364813, 21528654, 21430351, 21463120, 21495889, 21168159, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 21233698, 852004, 1015845, 21299271, 21594184, 21659721,
                    21725258, 21790795, 21856332, 21364813, 21528654, 21430351, 21463120,
                    21495889, 2167701559, 21135363, 22183962, 2171273244, 2169733175,
                    2169765943, 22315066, 22347838, 2169765943, 22315066, 22347838,
                    2169765943, 22315066, 22347838, 22413371, 22446144, 2169765943,
                    22315066, 22347838, 22609948, 22642717, 22708255, 22773793, 22675486,
                    22741024, 22806559, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 22806559, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    22872098, 23560227, 852004, 1015845, 22937671, 23232584, 23298121,
                    23363658, 23429195, 23494732, 23003213, 23167054, 23068751, 23101520,
                    23134289, 22806559, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 852004, 1015845, 22937671,
                    23232584, 23298121, 23363658, 23429195, 23494732, 23003213, 23167054,
                    23068751, 23101520, 23134289, 22806559, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 23003213,
                    23167054, 23068751, 23101520, 23134289, 22806559, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    23068751, 23101520, 23134289, 22806559, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 22806559,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 22806559, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 22806559, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    23068751, 23101520, 23134289, 22806559, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 23003213,
                    23167054, 23068751, 23101520, 23134289, 22806559, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    23003213, 23167054, 23068751, 23101520, 23134289, 22806559, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 23003213, 23167054, 23068751, 23101520, 23134289, 22806559,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 23003213, 23167054, 23068751, 23101520, 23134289,
                    22806559, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 23003213, 23167054, 23068751, 23101520,
                    23134289, 22806559, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 22872098, 852004, 1015845,
                    22937671, 23232584, 23298121, 23363658, 23429195, 23494732, 23003213,
                    23167054, 23068751, 23101520, 23134289, 22609948, 22642717, 22708255,
                    22773793, 23724091, 23756864, 2169733175, 2171338807, 23887931,
                    19857472, 2171535407, 24019008, 2171535407, 2169765943, 22315066,
                    22347838, 24182843, 24215620, 2169765943, 22315066, 22347838,
                    24313916, 21168159, 163872, 196646, 24346670, 24641584, 25493553,
                    25559090, 25690163, 25821236, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 2171863087, 2171895863, 24444994,
                    2169765943, 22315066, 22347838, 24543302, 21168159, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    21233698, 21921827, 852004, 1015845, 24608833, 21299271, 21594184,
                    21659721, 21725258, 21790795, 21856332, 21364813, 21528654, 21430351,
                    21463120, 21495889, 24674335, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 24674335, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 24739874, 25428003, 852004, 1015845, 24313916, 24805447,
                    25100360, 25165897, 25231434, 25296971, 25362508, 24870989, 25034830,
                    24936527, 24969296, 25002065, 24674335, 163872, 196646, 458805,
                    491574, 2148007991, 2148040760, 2148073529, 622650, 688190, 852004,
                    1015845, 24805447, 25100360, 25165897, 25231434, 25296971, 25362508,
                    24870989, 25034830, 24936527, 24969296, 25002065, 24674335, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 24870989, 25034830, 24936527, 24969296, 25002065, 24674335,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 24936527, 24969296, 25002065, 24674335, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 24674335, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 24674335, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    24674335, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 24936527, 24969296, 25002065, 24674335,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 24870989, 25034830, 24936527, 24969296, 25002065,
                    24674335, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 24870989, 25034830, 24936527, 24969296,
                    25002065, 24674335, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 24870989, 25034830, 24936527,
                    24969296, 25002065, 24674335, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 24870989,
                    25034830, 24936527, 24969296, 25002065, 24674335, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    24870989, 25034830, 24936527, 24969296, 25002065, 24674335, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 24739874, 852004, 1015845, 24805447, 25100360, 25165897,
                    25231434, 25296971, 25362508, 24870989, 25034830, 24936527, 24969296,
                    25002065, 24674335, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 24739874, 25428003, 852004,
                    1015845, 24313916, 24805447, 25100360, 25165897, 25231434, 25296971,
                    25362508, 24870989, 25034830, 24936527, 24969296, 25002065, 24674335,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 24739874, 25428003, 852004, 1015845, 24313916,
                    24805447, 25100360, 25165897, 25231434, 25296971, 25362508, 24870989,
                    25034830, 24936527, 24969296, 25002065, 21168159, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    21233698, 21921827, 852004, 1015845, 21299271, 21594184, 21659721,
                    21725258, 21790795, 21856332, 21364813, 21528654, 21430351, 21463120,
                    21495889, 25788481, 24674335, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 24739874,
                    25428003, 852004, 1015845, 25886780, 24805447, 25100360, 25165897,
                    25231434, 25296971, 25362508, 24870989, 25034830, 24936527, 24969296,
                    25002065, 2173403191, 2173435960, 26017861, 26869842, 26050591,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 26050591, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 26116130, 26804259, 852004,
                    1015845, 26181703, 26476616, 26542153, 26607690, 26673227, 26738764,
                    26247245, 26411086, 26312783, 26345552, 26378321, 26050591, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 852004, 1015845, 26181703, 26476616, 26542153, 26607690,
                    26673227, 26738764, 26247245, 26411086, 26312783, 26345552, 26378321,
                    26050591, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 26247245, 26411086, 26312783, 26345552,
                    26378321, 26050591, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 26312783, 26345552, 26378321,
                    26050591, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 26050591, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 26050591, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 26050591, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 26312783, 26345552, 26378321,
                    26050591, 163872, 196646, 458805, 491574, 2148007991, 2148040760,
                    2148073529, 622650, 688190, 26247245, 26411086, 26312783, 26345552,
                    26378321, 26050591, 163872, 196646, 458805, 491574, 2148007991,
                    2148040760, 2148073529, 622650, 688190, 26247245, 26411086, 26312783,
                    26345552, 26378321, 26050591, 163872, 196646, 458805, 491574,
                    2148007991, 2148040760, 2148073529, 622650, 688190, 26247245,
                    26411086, 26312783, 26345552, 26378321, 26050591, 163872, 196646,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    26247245, 26411086, 26312783, 26345552, 26378321, 26050591, 163872,
                    196646, 458805, 491574, 2148007991, 2148040760, 2148073529, 622650,
                    688190, 26247245, 26411086, 26312783, 26345552, 26378321, 26050591,
                    163872, 196646, 458805, 491574, 2148007991, 2148040760, 2148073529,
                    622650, 688190, 26116130, 852004, 1015845, 26181703, 26476616,
                    26542153, 26607690, 26673227, 26738764, 26247245, 26411086, 26312783,
                    26345552, 26378321, 2173403191, 2173435960, 26968125, 27000896,
                    2173403191, 2173435960, 21233698, 21921827, 852004, 1015845,
                    27066433, 21299271, 21594184, 21659721, 21725258, 21790795, 21856332,
                    21364813, 21528654, 21430351, 21463120, 21495889, 21168159, 163872,
                    196646, 24346670, 24641584, 25493553, 25559090, 25690163, 25821236,
                    458805, 491574, 2148007991, 2148040760, 2148073529, 622650, 688190,
                    27164733, 27263017, 24313916, 2174943287, 27492418, 2169765943,
                    22315066, 22347838, 27590720, 2174943287, 27656253, 2175238199,
                    27787322, 2169765943, 22315066, 22347838, 27852859, 22446144,
                    27951165, 27983936, 2175238199, 2175533141, 28115009, 28180545,
                    28246081, 28311617, 28377153, 28442689, 65536, 19693587, 20152342,
                    22052888, 22151193, 23920683, 27394092, 27689005,
                ];
                static SHIFT_TERM_OFFSETS: &[u32] = &[
                    0, 1, 9, 10, 21, 31, 31, 32, 42, 52, 54, 64, 74, 75, 75, 75, 75, 75,
                    75, 75, 85, 95, 105, 115, 131, 141, 154, 155, 165, 175, 185, 199,
                    200, 201, 201, 211, 216, 226, 229, 239, 239, 242, 252, 267, 277, 290,
                    305, 315, 328, 329, 339, 354, 364, 378, 388, 393, 403, 406, 416, 426,
                    426, 436, 436, 446, 449, 459, 464, 474, 479, 489, 494, 504, 509, 519,
                    524, 525, 525, 535, 545, 545, 555, 560, 570, 573, 583, 593, 603, 608,
                    618, 623, 633, 638, 648, 653, 669, 679, 692, 694, 694, 704, 709, 719,
                    722, 732, 742, 756, 766, 771, 781, 784, 794, 804, 814, 819, 829, 834,
                    844, 849, 859, 864, 864, 865, 865, 866, 876, 891, 901, 915, 925, 930,
                    940, 943, 953, 963, 973, 983, 986, 996, 1001, 1011, 1016, 1026, 1031,
                    1041, 1046, 1056, 1061, 1062, 1062, 1062, 1077, 1087, 1100, 1110,
                    1115, 1125, 1128, 1138, 1148, 1158, 1168, 1171, 1181, 1186, 1196,
                    1201, 1211, 1216, 1226, 1231, 1241, 1246, 1256, 1270, 1286, 1296,
                    1309, 1319, 1324, 1334, 1337, 1347, 1357, 1367, 1377, 1380, 1390,
                    1395, 1405, 1410, 1420, 1425, 1435, 1440, 1450, 1455, 1465, 1479,
                    1489, 1499, 1514, 1524, 1537, 1547, 1552, 1562, 1565, 1575, 1585,
                    1595, 1605, 1608, 1618, 1623, 1633, 1638, 1648, 1653, 1663, 1668,
                    1678, 1683, 1693, 1707, 1707, 1723, 1724, 1724, 1734, 1747, 1757,
                    1762, 1772, 1775, 1785, 1795, 1805, 1815, 1818, 1828, 1833, 1843,
                    1848, 1858, 1863, 1873, 1878, 1888, 1893, 1903, 1917, 1917, 1919,
                    1921, 1922, 1922, 1923, 1924, 1935, 1945, 1961, 1971, 1984, 1994,
                    1999, 2009, 2012, 2022, 2032, 2042, 2052, 2055, 2065, 2070, 2080,
                    2085, 2095, 2100, 2110, 2115, 2125, 2130, 2140, 2154, 2156, 2158,
                    2158, 2158, 2162, 2162, 2163, 2163, 2165, 2165, 2166, 2166, 2168,
                    2168, 2169, 2169, 2171, 2172, 2182, 2192, 2207, 2217, 2230, 2240,
                    2245, 2255, 2258, 2268, 2278, 2288, 2298, 2301, 2311, 2316, 2326,
                    2331, 2341, 2346, 2356, 2361, 2371, 2376, 2386, 2400, 2404, 2404,
                    2415, 2416, 2426, 2436, 2451, 2461, 2474, 2484, 2489, 2499, 2502,
                    2512, 2522, 2532, 2542, 2545, 2555, 2560, 2570, 2575, 2585, 2590,
                    2600, 2605, 2615, 2620, 2630, 2644, 2645, 2646, 2656, 2666, 2681,
                    2691, 2704, 2714, 2719, 2729, 2732, 2742, 2752, 2762, 2772, 2775,
                    2785, 2790, 2800, 2805, 2815, 2820, 2830, 2835, 2845, 2850, 2860,
                    2874, 2875, 2885, 2900, 2901, 2911, 2921, 2936, 2946, 2959, 2969,
                    2974, 2984, 2987, 2997, 3007, 3017, 3027, 3030, 3040, 3045, 3055,
                    3060, 3070, 3075, 3085, 3090, 3100, 3105, 3115, 3129, 3130, 3131,
                    3141, 3151, 3168, 3168, 3168, 3178, 3191, 3201, 3206, 3216, 3219,
                    3229, 3239, 3249, 3259, 3262, 3272, 3277, 3287, 3292, 3302, 3307,
                    3317, 3322, 3332, 3337, 3347, 3361, 3361, 3362, 3372, 3373, 3374,
                    3375, 3376, 3376, 3376, 3376, 3380, 3382, 3383, 3393, 3403, 3418,
                    3428, 3441, 3451, 3456, 3466, 3469, 3479, 3489, 3499, 3509, 3512,
                    3522, 3527, 3537, 3542, 3552, 3557, 3567, 3572, 3582, 3587, 3597,
                    3611, 3615, 3626, 3627, 3637, 3647, 3662, 3672, 3685, 3695, 3700,
                    3710, 3713, 3723, 3733, 3743, 3753, 3756, 3766, 3771, 3781, 3786,
                    3796, 3801, 3811, 3816, 3826, 3831, 3841, 3855, 3856, 3857, 3867,
                    3877, 3892, 3902, 3915, 3925, 3930, 3940, 3943, 3953, 3963, 3973,
                    3983, 3986, 3996, 4001, 4011, 4016, 4026, 4031, 4041, 4046, 4056,
                    4061, 4071, 4085, 4086, 4096, 4111, 4112, 4122, 4132, 4147, 4157,
                    4170, 4180, 4185, 4195, 4198, 4208, 4218, 4228, 4238, 4241, 4251,
                    4256, 4266, 4271, 4281, 4286, 4296, 4301, 4311, 4316, 4326, 4340,
                    4341, 4342, 4352, 4362, 4379, 4389, 4402, 4412, 4417, 4427, 4430,
                    4440, 4450, 4460, 4470, 4473, 4483, 4488, 4498, 4503, 4513, 4518,
                    4528, 4533, 4543, 4548, 4558, 4572, 4573, 4583, 4583, 4584, 4585,
                    4587, 4587, 4588, 4588, 4589, 4590, 4600, 4602, 4602, 4603, 4604,
                    4604, 4605, 4606, 4616, 4626, 4641, 4651, 4664, 4674, 4679, 4689,
                    4692, 4702, 4712, 4722, 4732, 4735, 4745, 4750, 4760, 4765, 4775,
                    4780, 4790, 4795, 4805, 4810, 4820, 4834, 4836, 4846, 4856, 4871,
                    4881, 4894, 4904, 4909, 4919, 4922, 4932, 4942, 4952, 4962, 4965,
                    4975, 4980, 4990, 4995, 5005, 5010, 5020, 5025, 5035, 5040, 5050,
                    5064, 5065, 5065, 5065, 5066, 5066, 5068, 5068, 5069, 5072, 5072,
                    5075, 5078, 5080, 5080, 5083, 5083, 5083, 5083, 5087, 5087, 5088,
                    5088, 5089, 5089, 5099, 5109, 5124, 5134, 5147, 5157, 5162, 5172,
                    5175, 5185, 5195, 5205, 5215, 5218, 5228, 5233, 5243, 5248, 5258,
                    5263, 5273, 5278, 5288, 5293, 5303, 5317, 5321, 5321, 5323, 5323,
                    5324, 5324, 5325, 5327, 5327, 5327, 5328, 5329, 5330, 5330, 5333,
                    5333, 5334, 5335, 5338, 5338, 5339, 5355, 5356, 5357, 5358, 5361,
                    5361, 5362, 5372, 5388, 5388, 5398, 5408, 5424, 5434, 5447, 5457,
                    5462, 5472, 5475, 5485, 5495, 5505, 5515, 5518, 5528, 5533, 5543,
                    5548, 5558, 5563, 5573, 5578, 5588, 5593, 5603, 5617, 5627, 5643,
                    5643, 5653, 5669, 5669, 5679, 5694, 5695, 5695, 5705, 5721, 5723,
                    5723, 5723, 5725, 5735, 5745, 5760, 5770, 5783, 5793, 5798, 5808,
                    5811, 5821, 5831, 5841, 5851, 5854, 5864, 5869, 5879, 5884, 5894,
                    5899, 5909, 5914, 5924, 5929, 5939, 5953, 5955, 5955, 5957, 5957,
                    5959, 5975, 5975, 5991, 5992, 5992, 5992, 5993, 5994, 5994, 5994,
                    5994, 5994, 5995, 5996, 5999, 5999, 6000, 6001, 6002, 6002, 6002,
                    6003, 6004, 6007, 6009, 6009, 6009, 6011, 6011, 6012, 6013, 6013,
                    6014, 6014, 6015, 6015, 6016, 6016, 6017, 6017, 6018, 6018, 6019,
                    6019, 6019, 6019, 6019, 6027,
                ];
                static SHIFT_NONTERM_DATA: &[u32] = &[
                    2175500288, 2176057345, 2175565826, 2175631375, 2175696913,
                    2175762451, 2175827988, 2175893527, 2175959064, 2175991834,
                    2176024604, 2176057383, 2147581992, 2155708419, 2154823715,
                    2148794405, 2148794406, 2155708457, 2152333347, 2148794405,
                    2148794406, 2147778596, 2147778646, 2153152547, 2148794405,
                    2148794406, 2152333347, 2148794405, 2148794406, 2147778596,
                    2147876951, 2147876952, 2152366115, 2148794405, 2148794406,
                    2152333347, 2148794405, 2148794406, 2148237347, 2148794405,
                    2148794406, 2152333347, 2148794405, 2148794406, 2148859939,
                    2148794405, 2148794406, 2151481396, 2152267865, 2152333347,
                    2148794405, 2148794406, 2148302883, 2148794405, 2148794406,
                    2148958243, 2148794405, 2148794406, 2150629428, 2152333347,
                    2148794405, 2148794406, 2148466723, 2148794405, 2148794406,
                    2148532309, 2148630563, 2148794405, 2148794406, 2148696099,
                    2148794405, 2148794406, 2148761635, 2148794405, 2148794406,
                    2148958243, 2148794405, 2148794406, 2149056564, 2149908569,
                    2148925475, 2148794405, 2148794406, 2149023779, 2148794405,
                    2148794406, 2149122083, 2148794405, 2148794406, 2149187619,
                    2148794405, 2148794406, 2149253155, 2148794405, 2148794406,
                    2149318691, 2148794405, 2148794406, 2148761635, 2148794405,
                    2148794406, 2149416995, 2148794405, 2148794406, 2149482531,
                    2148794405, 2148794406, 2149548067, 2148794405, 2148794406,
                    2149613603, 2148794405, 2148794406, 2149679139, 2148794405,
                    2148794406, 2149744675, 2148794405, 2148794406, 2149810211,
                    2148794405, 2148794406, 2149875747, 2148794405, 2148794406,
                    2150531107, 2148794405, 2148794406, 2152333347, 2148794405,
                    2148794406, 2150105123, 2148794405, 2148794406, 2150170659,
                    2148794405, 2148794406, 2149416995, 2148794405, 2148794406,
                    2149482531, 2148794405, 2148794406, 2150301731, 2148794405,
                    2148794406, 2150367267, 2148794405, 2148794406, 2150432803,
                    2148794405, 2148794406, 2150498339, 2148794405, 2148794406,
                    2150596643, 2148794405, 2148794406, 2150727715, 2148794405,
                    2148794406, 2150793251, 2148794405, 2148794406, 2148761635,
                    2148794405, 2148794406, 2150891555, 2148794405, 2148794406,
                    2150957091, 2148794405, 2148794406, 2151022627, 2148794405,
                    2148794406, 2149416995, 2148794405, 2148794406, 2149482531,
                    2148794405, 2148794406, 2151153699, 2148794405, 2148794406,
                    2151219235, 2148794405, 2148794406, 2151284771, 2148794405,
                    2148794406, 2151350307, 2148794405, 2148794406, 2151546915,
                    2148794405, 2148794406, 2151612451, 2148794405, 2148794406,
                    2151677987, 2148794405, 2148794406, 2151743523, 2148794405,
                    2148794406, 2148761635, 2148794405, 2148794406, 2149416995,
                    2148794405, 2148794406, 2149482531, 2148794405, 2148794406,
                    2151907363, 2148794405, 2148794406, 2151972899, 2148794405,
                    2148794406, 2152038435, 2148794405, 2148794406, 2152103971,
                    2148794405, 2148794406, 2152169507, 2148794405, 2148794406,
                    2152235043, 2148794405, 2148794406, 2152431651, 2148794405,
                    2148794406, 2152497187, 2148794405, 2148794406, 2152562723,
                    2148794405, 2148794406, 2148761635, 2148794405, 2148794406,
                    2149416995, 2148794405, 2148794406, 2149482531, 2148794405,
                    2148794406, 2152726563, 2148794405, 2148794406, 2152792099,
                    2148794405, 2148794406, 2152857635, 2148794405, 2148794406,
                    2152923171, 2148794405, 2148794406, 2152988707, 2148794405,
                    2148794406, 2153054243, 2148794405, 2148794406, 2153119779,
                    2148794405, 2148794406, 2153218083, 2148794405, 2148794406,
                    2153283619, 2148794405, 2148794406, 2153349155, 2148794405,
                    2148794406, 2148761635, 2148794405, 2148794406, 2149416995,
                    2148794405, 2148794406, 2149482531, 2148794405, 2148794406,
                    2153512995, 2148794405, 2148794406, 2153578531, 2148794405,
                    2148794406, 2153644067, 2148794405, 2148794406, 2153709603,
                    2148794405, 2148794406, 2153775139, 2148794405, 2148794406,
                    2153840675, 2148794405, 2148794406, 2153906211, 2148794405,
                    2148794406, 2154004515, 2148794405, 2148794406, 2152333347,
                    2148794405, 2148794406, 2154070051, 2148794405, 2148794406,
                    2154135587, 2148794405, 2148794406, 2154201123, 2148794405,
                    2148794406, 2148761635, 2148794405, 2148794406, 2149416995,
                    2148794405, 2148794406, 2149482531, 2148794405, 2148794406,
                    2154364963, 2148794405, 2148794406, 2154430499, 2148794405,
                    2148794406, 2154496035, 2148794405, 2148794406, 2154561571,
                    2148794405, 2148794406, 2154627107, 2148794405, 2148794406,
                    2154692643, 2148794405, 2148794406, 2154758179, 2148794405,
                    2148794406, 2155675696, 2155675697, 2154954787, 2148794405,
                    2148794406, 2155020323, 2148794405, 2148794406, 2155085859,
                    2148794405, 2148794406, 2148761635, 2148794405, 2148794406,
                    2149416995, 2148794405, 2148794406, 2149482531, 2148794405,
                    2148794406, 2155249699, 2148794405, 2148794406, 2155315235,
                    2148794405, 2148794406, 2155380771, 2148794405, 2148794406,
                    2155446307, 2148794405, 2148794406, 2155511843, 2148794405,
                    2148794406, 2155577379, 2148794405, 2148794406, 2155642915,
                    2148794405, 2148794406, 2163408900, 2163408938, 2162393093,
                    2155806768, 2155806769, 2156822530, 2155905064, 2156756995,
                    2155970595, 2148794405, 2148794406, 2156757033, 2152333347,
                    2148794405, 2148794406, 2155675696, 2155675697, 2156036131,
                    2148794405, 2148794406, 2156101667, 2148794405, 2148794406,
                    2156167203, 2148794405, 2148794406, 2148761635, 2148794405,
                    2148794406, 2149416995, 2148794405, 2148794406, 2149482531,
                    2148794405, 2148794406, 2156331043, 2148794405, 2148794406,
                    2156396579, 2148794405, 2148794406, 2156462115, 2148794405,
                    2148794406, 2156527651, 2148794405, 2148794406, 2156593187,
                    2148794405, 2148794406, 2156658723, 2148794405, 2148794406,
                    2156724259, 2148794405, 2148794406, 2158297092, 2158297130,
                    2156888069, 2158198790, 2157281287, 2158198834, 2158231603,
                    2157314053, 2157412387, 2148794405, 2148794406, 2152333347,
                    2148794405, 2148794406, 2157477923, 2148794405, 2148794406,
                    2157543459, 2148794405, 2148794406, 2157608995, 2148794405,
                    2148794406, 2148761635, 2148794405, 2148794406, 2149416995,
                    2148794405, 2148794406, 2149482531, 2148794405, 2148794406,
                    2157772835, 2148794405, 2148794406, 2157838371, 2148794405,
                    2148794406, 2157903907, 2148794405, 2148794406, 2157969443,
                    2148794405, 2148794406, 2158034979, 2148794405, 2148794406,
                    2158100515, 2148794405, 2148794406, 2158166051, 2148794405,
                    2148794406, 2158198790, 2157281287, 2156756995, 2155970595,
                    2148794405, 2148794406, 2159181832, 2159181867, 2158395427,
                    2148794405, 2148794406, 2152333347, 2148794405, 2148794406,
                    2158460963, 2148794405, 2148794406, 2158526499, 2148794405,
                    2148794406, 2158592035, 2148794405, 2148794406, 2148761635,
                    2148794405, 2148794406, 2149416995, 2148794405, 2148794406,
                    2149482531, 2148794405, 2148794406, 2158755875, 2148794405,
                    2148794406, 2158821411, 2148794405, 2148794406, 2158886947,
                    2148794405, 2148794406, 2158952483, 2148794405, 2148794406,
                    2159018019, 2148794405, 2148794406, 2159083555, 2148794405,
                    2148794406, 2159149091, 2148794405, 2148794406, 2160197641,
                    2160197676, 2159312931, 2148794405, 2148794406, 2160099380,
                    2152333347, 2148794405, 2148794406, 2159378467, 2148794405,
                    2148794406, 2159444003, 2148794405, 2148794406, 2159509539,
                    2148794405, 2148794406, 2148761635, 2148794405, 2148794406,
                    2149416995, 2148794405, 2148794406, 2149482531, 2148794405,
                    2148794406, 2159673379, 2148794405, 2148794406, 2159738915,
                    2148794405, 2148794406, 2159804451, 2148794405, 2148794406,
                    2159869987, 2148794405, 2148794406, 2159935523, 2148794405,
                    2148794406, 2160001059, 2148794405, 2148794406, 2160066595,
                    2148794405, 2148794406, 2160164899, 2148794405, 2148794406,
                    2161082378, 2161082413, 2160295971, 2148794405, 2148794406,
                    2152333347, 2148794405, 2148794406, 2160361507, 2148794405,
                    2148794406, 2160427043, 2148794405, 2148794406, 2160492579,
                    2148794405, 2148794406, 2148761635, 2148794405, 2148794406,
                    2149416995, 2148794405, 2148794406, 2149482531, 2148794405,
                    2148794406, 2160656419, 2148794405, 2148794406, 2160721955,
                    2148794405, 2148794406, 2160787491, 2148794405, 2148794406,
                    2160853027, 2148794405, 2148794406, 2160918563, 2148794405,
                    2148794406, 2160984099, 2148794405, 2148794406, 2161049635,
                    2148794405, 2148794406, 2162163723, 2162163758, 2162098188,
                    2161213475, 2148794405, 2148794406, 2162098229, 2152333347,
                    2148794405, 2148794406, 2162065421, 2162065462, 2161344547,
                    2148794405, 2148794406, 2161410083, 2148794405, 2148794406,
                    2161475619, 2148794405, 2148794406, 2148761635, 2148794405,
                    2148794406, 2149416995, 2148794405, 2148794406, 2149482531,
                    2148794405, 2148794406, 2161639459, 2148794405, 2148794406,
                    2161704995, 2148794405, 2148794406, 2161770531, 2148794405,
                    2148794406, 2161836067, 2148794405, 2148794406, 2161901603,
                    2148794405, 2148794406, 2161967139, 2148794405, 2148794406,
                    2162032675, 2148794405, 2148794406, 2162098188, 2161213475,
                    2148794405, 2148794406, 2162360334, 2162360367, 2162327607,
                    2162327608, 2163343366, 2162425863, 2163343410, 2158231603,
                    2162458629, 2162556963, 2148794405, 2148794406, 2152333347,
                    2148794405, 2148794406, 2162622499, 2148794405, 2148794406,
                    2162688035, 2148794405, 2148794406, 2162753571, 2148794405,
                    2148794406, 2148761635, 2148794405, 2148794406, 2149416995,
                    2148794405, 2148794406, 2149482531, 2148794405, 2148794406,
                    2162917411, 2148794405, 2148794406, 2162982947, 2148794405,
                    2148794406, 2163048483, 2148794405, 2148794406, 2163114019,
                    2148794405, 2148794406, 2163179555, 2148794405, 2148794406,
                    2163245091, 2148794405, 2148794406, 2163310627, 2148794405,
                    2148794406, 2163343366, 2162425863, 2155708419, 2154823715,
                    2148794405, 2148794406, 2164293640, 2164293675, 2163507235,
                    2148794405, 2148794406, 2152333347, 2148794405, 2148794406,
                    2163572771, 2148794405, 2148794406, 2163638307, 2148794405,
                    2148794406, 2163703843, 2148794405, 2148794406, 2148761635,
                    2148794405, 2148794406, 2149416995, 2148794405, 2148794406,
                    2149482531, 2148794405, 2148794406, 2163867683, 2148794405,
                    2148794406, 2163933219, 2148794405, 2148794406, 2163998755,
                    2148794405, 2148794406, 2164064291, 2148794405, 2148794406,
                    2164129827, 2148794405, 2148794406, 2164195363, 2148794405,
                    2148794406, 2164260899, 2148794405, 2148794406, 2165309449,
                    2165309484, 2164424739, 2148794405, 2148794406, 2165211188,
                    2152333347, 2148794405, 2148794406, 2164490275, 2148794405,
                    2148794406, 2164555811, 2148794405, 2148794406, 2164621347,
                    2148794405, 2148794406, 2148761635, 2148794405, 2148794406,
                    2149416995, 2148794405, 2148794406, 2149482531, 2148794405,
                    2148794406, 2164785187, 2148794405, 2148794406, 2164850723,
                    2148794405, 2148794406, 2164916259, 2148794405, 2148794406,
                    2164981795, 2148794405, 2148794406, 2165047331, 2148794405,
                    2148794406, 2165112867, 2148794405, 2148794406, 2165178403,
                    2148794405, 2148794406, 2165276707, 2148794405, 2148794406,
                    2166194186, 2166194221, 2165407779, 2148794405, 2148794406,
                    2152333347, 2148794405, 2148794406, 2165473315, 2148794405,
                    2148794406, 2165538851, 2148794405, 2148794406, 2165604387,
                    2148794405, 2148794406, 2148761635, 2148794405, 2148794406,
                    2149416995, 2148794405, 2148794406, 2149482531, 2148794405,
                    2148794406, 2165768227, 2148794405, 2148794406, 2165833763,
                    2148794405, 2148794406, 2165899299, 2148794405, 2148794406,
                    2165964835, 2148794405, 2148794406, 2166030371, 2148794405,
                    2148794406, 2166095907, 2148794405, 2148794406, 2166161443,
                    2148794405, 2148794406, 2162163723, 2162163758, 2167111692,
                    2166325283, 2148794405, 2148794406, 2167111733, 2152333347,
                    2148794405, 2148794406, 2162065421, 2162065462, 2166390819,
                    2148794405, 2148794406, 2166456355, 2148794405, 2148794406,
                    2166521891, 2148794405, 2148794406, 2148761635, 2148794405,
                    2148794406, 2149416995, 2148794405, 2148794406, 2149482531,
                    2148794405, 2148794406, 2166685731, 2148794405, 2148794406,
                    2166751267, 2148794405, 2148794406, 2166816803, 2148794405,
                    2148794406, 2166882339, 2148794405, 2148794406, 2166947875,
                    2148794405, 2148794406, 2167013411, 2148794405, 2148794406,
                    2167078947, 2148794405, 2148794406, 2167111692, 2166325283,
                    2148794405, 2148794406, 2167406650, 2167406651, 2167275577,
                    2167570448, 2167570492, 2148958243, 2148794405, 2148794406,
                    2167504948, 2167570448, 2168586258, 2168586301, 2167799843,
                    2148794405, 2148794406, 2152333347, 2148794405, 2148794406,
                    2167865379, 2148794405, 2148794406, 2167930915, 2148794405,
                    2148794406, 2167996451, 2148794405, 2148794406, 2148761635,
                    2148794405, 2148794406, 2149416995, 2148794405, 2148794406,
                    2149482531, 2148794405, 2148794406, 2168160291, 2148794405,
                    2148794406, 2168225827, 2148794405, 2148794406, 2168291363,
                    2148794405, 2148794406, 2168356899, 2148794405, 2148794406,
                    2168422435, 2148794405, 2148794406, 2168487971, 2148794405,
                    2148794406, 2168553507, 2148794405, 2148794406, 2169503752,
                    2169503787, 2168684579, 2148794405, 2148794406, 2152333347,
                    2148794405, 2148794406, 2168750115, 2148794405, 2148794406,
                    2168815651, 2148794405, 2148794406, 2168881187, 2148794405,
                    2148794406, 2148761635, 2148794405, 2148794406, 2149416995,
                    2148794405, 2148794406, 2149482531, 2148794405, 2148794406,
                    2169045027, 2148794405, 2148794406, 2169110563, 2148794405,
                    2148794406, 2169176099, 2148794405, 2148794406, 2169241635,
                    2148794405, 2148794406, 2169307171, 2148794405, 2148794406,
                    2169372707, 2148794405, 2148794406, 2169438243, 2148794405,
                    2148794406, 2168586258, 2169602056, 2169602091, 2171273281,
                    2171174933, 2171174974, 2170060830, 2169864222, 2169864266,
                    2169995294, 2169962526, 2171109398, 2171109439, 2171142208,
                    2170322979, 2148794405, 2148794406, 2152333347, 2148794405,
                    2148794406, 2170388515, 2148794405, 2148794406, 2170454051,
                    2148794405, 2148794406, 2170519587, 2148794405, 2148794406,
                    2148761635, 2148794405, 2148794406, 2149416995, 2148794405,
                    2148794406, 2149482531, 2148794405, 2148794406, 2170683427,
                    2148794405, 2148794406, 2170748963, 2148794405, 2148794406,
                    2170814499, 2148794405, 2148794406, 2170880035, 2148794405,
                    2148794406, 2170945571, 2148794405, 2148794406, 2171011107,
                    2148794405, 2148794406, 2171076643, 2148794405, 2148794406,
                    2171109398, 2171174933, 2171338809, 2171469849, 2171469890,
                    2171633731, 2171535430, 2171469849, 2171535430, 2171600926,
                    2171764804, 2171764805, 2171731998, 2174844959, 2174582816,
                    2174517283, 2148794405, 2148794406, 2174582861, 2174615630,
                    2171863110, 2171994191, 2171994192, 2171961374, 2172059683,
                    2148794405, 2148794406, 2172190755, 2148794405, 2148794406,
                    2152333347, 2148794405, 2148794406, 2174713887, 2172256291,
                    2148794405, 2148794406, 2172321827, 2148794405, 2148794406,
                    2172387363, 2148794405, 2148794406, 2148761635, 2148794405,
                    2148794406, 2149416995, 2148794405, 2148794406, 2149482531,
                    2148794405, 2148794406, 2172551203, 2148794405, 2148794406,
                    2172616739, 2148794405, 2148794406, 2172682275, 2148794405,
                    2148794406, 2172747811, 2148794405, 2148794406, 2172813347,
                    2148794405, 2148794406, 2172878883, 2148794405, 2148794406,
                    2172944419, 2148794405, 2148794406, 2173009955, 2148794405,
                    2148794406, 2174681119, 2173108259, 2148794405, 2148794406,
                    2173141023, 2173206563, 2148794405, 2148794406, 2173239380,
                    2173337635, 2148794405, 2148794406, 2174418977, 2173468706,
                    2174419027, 2173567011, 2148794405, 2148794406, 2152333347,
                    2148794405, 2148794406, 2173632547, 2148794405, 2148794406,
                    2173698083, 2148794405, 2148794406, 2173763619, 2148794405,
                    2148794406, 2148761635, 2148794405, 2148794406, 2149416995,
                    2148794405, 2148794406, 2149482531, 2148794405, 2148794406,
                    2173927459, 2148794405, 2148794406, 2173992995, 2148794405,
                    2148794406, 2174058531, 2148794405, 2148794406, 2174124067,
                    2148794405, 2148794406, 2174189603, 2148794405, 2148794406,
                    2174255139, 2148794405, 2148794406, 2174320675, 2148794405,
                    2148794406, 2174386210, 2174418977, 2173468706, 2174582816,
                    2174517283, 2148794405, 2148794406, 2174812241, 2174812242,
                    2174779423, 2175041563, 2175041607, 2175107144, 2175008798,
                    2175041563, 2175402013, 2175402057, 2175369291, 2175369292,
                    2175303710, 2175303754, 2175402013, 2176057345, 2175565826,
                    2175631375, 2175696913, 2175762451, 2175827988, 2175893527,
                    2175959064, 2175991834, 2176024604,
                ];
                static SHIFT_NONTERM_OFFSETS: &[u32] = &[
                    0, 0, 12, 13, 18, 21, 21, 23, 26, 29, 32, 35, 38, 38, 38, 38, 38, 38,
                    38, 38, 41, 44, 49, 52, 52, 55, 55, 55, 59, 62, 65, 65, 66, 66, 66,
                    69, 69, 72, 72, 75, 75, 75, 80, 80, 83, 83, 83, 86, 86, 86, 89, 89,
                    92, 92, 95, 95, 98, 98, 101, 104, 104, 107, 107, 110, 110, 113, 113,
                    116, 116, 119, 119, 122, 122, 125, 125, 125, 125, 128, 131, 131, 134,
                    134, 137, 137, 140, 143, 146, 146, 149, 149, 152, 152, 155, 155, 155,
                    158, 158, 158, 158, 161, 161, 164, 164, 167, 170, 170, 173, 173, 176,
                    176, 179, 182, 185, 185, 188, 188, 191, 191, 194, 194, 194, 194, 194,
                    194, 197, 197, 200, 200, 203, 203, 206, 206, 209, 212, 215, 218, 218,
                    221, 221, 224, 224, 227, 227, 230, 230, 233, 233, 233, 233, 233, 233,
                    236, 236, 239, 239, 242, 242, 245, 248, 251, 254, 254, 257, 257, 260,
                    260, 263, 263, 266, 266, 269, 269, 272, 272, 272, 275, 275, 278, 278,
                    281, 281, 284, 287, 290, 293, 293, 296, 296, 299, 299, 302, 302, 305,
                    305, 308, 308, 311, 311, 314, 317, 317, 320, 320, 323, 323, 326, 326,
                    329, 332, 335, 338, 338, 341, 341, 344, 344, 347, 347, 350, 350, 353,
                    353, 356, 356, 356, 358, 358, 358, 361, 361, 364, 364, 367, 367, 370,
                    373, 376, 379, 379, 382, 382, 385, 385, 388, 388, 391, 391, 394, 394,
                    397, 397, 397, 399, 400, 402, 402, 403, 404, 409, 412, 414, 417, 417,
                    420, 420, 423, 423, 426, 429, 432, 435, 435, 438, 438, 441, 441, 444,
                    444, 447, 447, 450, 450, 453, 453, 455, 456, 456, 456, 460, 460, 460,
                    460, 460, 460, 460, 460, 460, 460, 460, 460, 461, 461, 464, 467, 467,
                    470, 470, 473, 473, 476, 476, 479, 482, 485, 488, 488, 491, 491, 494,
                    494, 497, 497, 500, 500, 503, 503, 506, 506, 508, 508, 512, 514, 517,
                    520, 520, 523, 523, 526, 526, 529, 529, 532, 535, 538, 541, 541, 544,
                    544, 547, 547, 550, 550, 553, 553, 556, 556, 559, 559, 561, 561, 565,
                    568, 568, 571, 571, 574, 574, 577, 577, 580, 583, 586, 589, 589, 592,
                    592, 595, 595, 598, 598, 601, 601, 604, 604, 607, 607, 607, 610, 610,
                    612, 615, 618, 618, 621, 621, 624, 624, 627, 627, 630, 633, 636, 639,
                    639, 642, 642, 645, 645, 648, 648, 651, 651, 654, 654, 657, 657, 659,
                    659, 664, 667, 669, 669, 669, 672, 672, 675, 675, 678, 678, 681, 684,
                    687, 690, 690, 693, 693, 696, 696, 699, 699, 702, 702, 705, 705, 708,
                    708, 708, 708, 712, 714, 714, 716, 716, 716, 716, 716, 720, 721, 721,
                    724, 727, 727, 730, 730, 733, 733, 736, 736, 739, 742, 745, 748, 748,
                    751, 751, 754, 754, 757, 757, 760, 760, 763, 763, 766, 766, 768, 772,
                    774, 777, 780, 780, 783, 783, 786, 786, 789, 789, 792, 795, 798, 801,
                    801, 804, 804, 807, 807, 810, 810, 813, 813, 816, 816, 819, 819, 821,
                    821, 825, 828, 828, 831, 831, 834, 834, 837, 837, 840, 843, 846, 849,
                    849, 852, 852, 855, 855, 858, 858, 861, 861, 864, 864, 867, 867, 867,
                    870, 870, 872, 875, 878, 878, 881, 881, 884, 884, 887, 887, 890, 893,
                    896, 899, 899, 902, 902, 905, 905, 908, 908, 911, 911, 914, 914, 917,
                    917, 919, 919, 924, 927, 929, 932, 932, 935, 935, 938, 938, 941, 944,
                    947, 950, 950, 953, 953, 956, 956, 959, 959, 962, 962, 965, 965, 968,
                    968, 968, 972, 972, 974, 975, 975, 975, 975, 975, 975, 977, 981, 981,
                    981, 981, 982, 982, 984, 984, 987, 990, 990, 993, 993, 996, 996, 999,
                    999, 1002, 1005, 1008, 1011, 1011, 1014, 1014, 1017, 1017, 1020,
                    1020, 1023, 1023, 1026, 1026, 1029, 1029, 1031, 1034, 1037, 1037,
                    1040, 1040, 1043, 1043, 1046, 1046, 1049, 1052, 1055, 1058, 1058,
                    1061, 1061, 1064, 1064, 1067, 1067, 1070, 1070, 1073, 1073, 1076,
                    1076, 1077, 1077, 1077, 1079, 1079, 1080, 1080, 1082, 1083, 1083,
                    1085, 1086, 1086, 1086, 1087, 1087, 1087, 1087, 1090, 1090, 1090,
                    1090, 1090, 1090, 1093, 1096, 1096, 1099, 1099, 1102, 1102, 1105,
                    1105, 1108, 1111, 1114, 1117, 1117, 1120, 1120, 1123, 1123, 1126,
                    1126, 1129, 1129, 1132, 1132, 1135, 1135, 1136, 1136, 1136, 1136,
                    1137, 1137, 1138, 1138, 1138, 1138, 1142, 1142, 1144, 1144, 1145,
                    1145, 1145, 1147, 1148, 1148, 1149, 1155, 1156, 1156, 1158, 1159,
                    1159, 1159, 1162, 1162, 1162, 1165, 1168, 1169, 1172, 1172, 1175,
                    1175, 1178, 1178, 1181, 1184, 1187, 1190, 1190, 1193, 1193, 1196,
                    1196, 1199, 1199, 1202, 1202, 1205, 1205, 1208, 1208, 1211, 1212,
                    1212, 1215, 1216, 1216, 1220, 1220, 1220, 1220, 1223, 1223, 1226,
                    1226, 1226, 1226, 1229, 1232, 1232, 1235, 1235, 1238, 1238, 1241,
                    1241, 1244, 1247, 1250, 1253, 1253, 1256, 1256, 1259, 1259, 1262,
                    1262, 1265, 1265, 1268, 1268, 1271, 1271, 1272, 1272, 1272, 1272,
                    1274, 1274, 1274, 1278, 1278, 1278, 1278, 1280, 1281, 1281, 1281,
                    1281, 1281, 1284, 1284, 1285, 1285, 1285, 1286, 1286, 1286, 1286,
                    1288, 1290, 1292, 1292, 1292, 1292, 1292, 1292, 1293, 1293, 1293,
                    1293, 1293, 1293, 1293, 1293, 1293, 1293, 1293, 1293, 1293, 1293,
                    1293, 1293, 1293, 1293, 1303,
                ];
                static REDUCE_DATA: &[u32] = &[
                    31, 1, 98, 32, 1, 98, 38, 1, 98, 53, 1, 98, 54, 1, 98, 55, 1, 98, 56,
                    1, 98, 57, 1, 98, 58, 1, 98, 62, 1, 98, 79, 1, 98, 2, 1, 92, 3, 1,
                    92, 4, 1, 92, 5, 1, 92, 6, 1, 92, 7, 1, 92, 10, 1, 92, 12, 1, 92, 13,
                    1, 92, 14, 1, 92, 15, 1, 92, 16, 1, 92, 18, 1, 92, 28, 1, 92, 29, 1,
                    92, 31, 1, 92, 33, 1, 92, 34, 1, 92, 35, 1, 92, 36, 1, 92, 37, 1, 92,
                    39, 1, 92, 40, 1, 92, 41, 1, 92, 42, 1, 92, 58, 1, 92, 59, 1, 92, 60,
                    1, 92, 61, 1, 92, 62, 1, 92, 63, 1, 92, 64, 1, 92, 65, 1, 92, 67, 1,
                    92, 71, 1, 92, 72, 1, 92, 73, 1, 92, 74, 1, 92, 75, 1, 92, 76, 1, 92,
                    77, 1, 92, 78, 1, 92, 79, 1, 92, 80, 1, 92, 81, 1, 92, 42, 1, 186, 2,
                    1, 80, 3, 1, 80, 4, 1, 80, 5, 1, 80, 6, 1, 80, 7, 1, 80, 10, 1, 80,
                    12, 1, 80, 13, 1, 80, 14, 1, 80, 15, 1, 80, 16, 1, 80, 18, 1, 80, 28,
                    1, 80, 29, 1, 80, 31, 1, 80, 33, 1, 80, 34, 1, 80, 35, 1, 80, 36, 1,
                    80, 37, 1, 80, 39, 1, 80, 40, 1, 80, 41, 1, 80, 42, 1, 80, 59, 1, 80,
                    60, 1, 80, 61, 1, 80, 63, 1, 80, 64, 1, 80, 65, 1, 80, 71, 1, 80, 72,
                    1, 80, 73, 1, 80, 74, 1, 80, 75, 1, 80, 76, 1, 80, 77, 1, 80, 78, 1,
                    80, 79, 1, 80, 80, 1, 80, 81, 1, 80, 2, 1, 90, 3, 1, 90, 4, 1, 90, 5,
                    1, 90, 6, 1, 90, 7, 1, 90, 10, 1, 90, 12, 1, 90, 13, 1, 90, 14, 1,
                    90, 15, 1, 90, 16, 1, 90, 18, 1, 90, 28, 1, 90, 29, 1, 90, 31, 1, 90,
                    33, 1, 90, 34, 1, 90, 35, 1, 90, 36, 1, 90, 37, 1, 90, 39, 1, 90, 40,
                    1, 90, 41, 1, 90, 42, 1, 90, 58, 1, 90, 59, 1, 90, 60, 1, 90, 61, 1,
                    90, 62, 1, 90, 63, 1, 90, 64, 1, 90, 65, 1, 90, 67, 1, 90, 71, 1, 90,
                    72, 1, 90, 73, 1, 90, 74, 1, 90, 75, 1, 90, 76, 1, 90, 77, 1, 90, 78,
                    1, 90, 79, 1, 90, 80, 1, 90, 81, 1, 90, 2, 1, 91, 3, 1, 91, 4, 1, 91,
                    5, 1, 91, 6, 1, 91, 7, 1, 91, 10, 1, 91, 12, 1, 91, 13, 1, 91, 14, 1,
                    91, 15, 1, 91, 16, 1, 91, 18, 1, 91, 28, 1, 91, 29, 1, 91, 31, 1, 91,
                    33, 1, 91, 34, 1, 91, 35, 1, 91, 36, 1, 91, 37, 1, 91, 39, 1, 91, 40,
                    1, 91, 41, 1, 91, 42, 1, 91, 58, 1, 91, 59, 1, 91, 60, 1, 91, 61, 1,
                    91, 62, 1, 91, 63, 1, 91, 64, 1, 91, 65, 1, 91, 67, 1, 91, 71, 1, 91,
                    72, 1, 91, 73, 1, 91, 74, 1, 91, 75, 1, 91, 76, 1, 91, 77, 1, 91, 78,
                    1, 91, 79, 1, 91, 80, 1, 91, 81, 1, 91, 2, 1, 87, 3, 1, 87, 4, 1, 87,
                    5, 1, 87, 6, 1, 87, 7, 1, 87, 10, 1, 87, 12, 1, 87, 13, 1, 87, 14, 1,
                    87, 15, 1, 87, 16, 1, 87, 18, 1, 87, 28, 1, 87, 29, 1, 87, 31, 1, 87,
                    33, 1, 87, 34, 1, 87, 35, 1, 87, 36, 1, 87, 37, 1, 87, 39, 1, 87, 40,
                    1, 87, 41, 1, 87, 42, 1, 87, 58, 1, 87, 59, 1, 87, 60, 1, 87, 61, 1,
                    87, 62, 1, 87, 63, 1, 87, 64, 1, 87, 65, 1, 87, 67, 1, 87, 71, 1, 87,
                    72, 1, 87, 73, 1, 87, 74, 1, 87, 75, 1, 87, 76, 1, 87, 77, 1, 87, 78,
                    1, 87, 79, 1, 87, 80, 1, 87, 81, 1, 87, 2, 1, 88, 3, 1, 88, 4, 1, 88,
                    5, 1, 88, 6, 1, 88, 7, 1, 88, 10, 1, 88, 12, 1, 88, 13, 1, 88, 14, 1,
                    88, 15, 1, 88, 16, 1, 88, 18, 1, 88, 28, 1, 88, 29, 1, 88, 31, 1, 88,
                    33, 1, 88, 34, 1, 88, 35, 1, 88, 36, 1, 88, 37, 1, 88, 39, 1, 88, 40,
                    1, 88, 41, 1, 88, 42, 1, 88, 58, 1, 88, 59, 1, 88, 60, 1, 88, 61, 1,
                    88, 62, 1, 88, 63, 1, 88, 64, 1, 88, 65, 1, 88, 67, 1, 88, 71, 1, 88,
                    72, 1, 88, 73, 1, 88, 74, 1, 88, 75, 1, 88, 76, 1, 88, 77, 1, 88, 78,
                    1, 88, 79, 1, 88, 80, 1, 88, 81, 1, 88, 2, 1, 89, 3, 1, 89, 4, 1, 89,
                    5, 1, 89, 6, 1, 89, 7, 1, 89, 10, 1, 89, 12, 1, 89, 13, 1, 89, 14, 1,
                    89, 15, 1, 89, 16, 1, 89, 18, 1, 89, 28, 1, 89, 29, 1, 89, 31, 1, 89,
                    33, 1, 89, 34, 1, 89, 35, 1, 89, 36, 1, 89, 37, 1, 89, 39, 1, 89, 40,
                    1, 89, 41, 1, 89, 42, 1, 89, 58, 1, 89, 59, 1, 89, 60, 1, 89, 61, 1,
                    89, 62, 1, 89, 63, 1, 89, 64, 1, 89, 65, 1, 89, 67, 1, 89, 71, 1, 89,
                    72, 1, 89, 73, 1, 89, 74, 1, 89, 75, 1, 89, 76, 1, 89, 77, 1, 89, 78,
                    1, 89, 79, 1, 89, 80, 1, 89, 81, 1, 89, 63, 1, 188, 34, 1, 65, 35, 1,
                    65, 59, 1, 65, 35, 1, 64, 59, 1, 64, 32, 1, 181, 2, 1, 78, 3, 1, 78,
                    4, 1, 78, 5, 1, 78, 6, 1, 78, 7, 1, 78, 10, 1, 78, 12, 1, 78, 13, 1,
                    78, 14, 1, 78, 15, 1, 78, 16, 1, 78, 18, 1, 78, 28, 1, 78, 29, 1, 78,
                    31, 1, 78, 33, 1, 78, 34, 1, 78, 35, 1, 78, 36, 1, 78, 37, 1, 78, 39,
                    1, 78, 40, 1, 78, 41, 1, 78, 42, 1, 78, 59, 1, 78, 60, 1, 78, 61, 1,
                    78, 63, 1, 78, 64, 1, 78, 65, 1, 78, 71, 1, 78, 72, 1, 78, 73, 1, 78,
                    74, 1, 78, 75, 1, 78, 76, 1, 78, 77, 1, 78, 78, 1, 78, 79, 1, 78, 80,
                    1, 78, 81, 1, 78, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1,
                    66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66,
                    34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 71, 1, 72, 72,
                    1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1,
                    72, 2, 1, 74, 3, 1, 74, 4, 1, 74, 5, 1, 74, 6, 1, 74, 7, 1, 74, 10,
                    1, 74, 12, 1, 74, 13, 1, 74, 14, 1, 74, 15, 1, 74, 16, 1, 74, 18, 1,
                    74, 28, 1, 74, 29, 1, 74, 31, 1, 74, 33, 1, 74, 34, 1, 74, 35, 1, 74,
                    36, 1, 74, 37, 1, 74, 39, 1, 74, 40, 1, 74, 41, 1, 74, 42, 1, 74, 59,
                    1, 74, 60, 1, 74, 61, 1, 74, 63, 1, 74, 64, 1, 74, 65, 1, 74, 71, 1,
                    74, 72, 1, 74, 73, 1, 74, 74, 1, 74, 75, 1, 74, 76, 1, 74, 77, 1, 74,
                    78, 1, 74, 79, 1, 74, 80, 1, 74, 81, 1, 74, 2, 1, 81, 3, 1, 81, 4, 1,
                    81, 5, 1, 81, 6, 1, 81, 7, 1, 81, 10, 1, 81, 12, 1, 81, 13, 1, 81,
                    14, 1, 81, 15, 1, 81, 16, 1, 81, 18, 1, 81, 28, 1, 81, 29, 1, 81, 31,
                    1, 81, 33, 1, 81, 34, 1, 81, 35, 1, 81, 36, 1, 81, 37, 1, 81, 39, 1,
                    81, 40, 1, 81, 41, 1, 81, 42, 1, 81, 59, 1, 81, 60, 1, 81, 61, 1, 81,
                    63, 1, 81, 64, 1, 81, 65, 1, 81, 71, 1, 81, 72, 1, 81, 73, 1, 81, 74,
                    1, 81, 75, 1, 81, 76, 1, 81, 77, 1, 81, 78, 1, 81, 79, 1, 81, 80, 1,
                    81, 81, 1, 81, 59, 1, 188, 63, 1, 120, 64, 1, 120, 34, 1, 65, 35, 1,
                    65, 63, 1, 65, 64, 1, 65, 59, 1, 120, 64, 1, 120, 34, 1, 65, 35, 1,
                    65, 59, 1, 65, 64, 1, 65, 59, 1, 187, 59, 1, 121, 64, 1, 121, 35, 1,
                    64, 59, 1, 64, 64, 1, 64, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66,
                    59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75,
                    1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1,
                    72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72,
                    76, 1, 72, 77, 1, 72, 78, 1, 72, 2, 1, 75, 3, 1, 75, 4, 1, 75, 5, 1,
                    75, 6, 1, 75, 7, 1, 75, 10, 1, 75, 12, 1, 75, 13, 1, 75, 14, 1, 75,
                    15, 1, 75, 16, 1, 75, 18, 1, 75, 28, 1, 75, 29, 1, 75, 31, 1, 75, 33,
                    1, 75, 34, 1, 75, 35, 1, 75, 36, 1, 75, 37, 1, 75, 39, 1, 75, 40, 1,
                    75, 41, 1, 75, 42, 1, 75, 59, 1, 75, 60, 1, 75, 61, 1, 75, 63, 1, 75,
                    64, 1, 75, 65, 1, 75, 71, 1, 75, 72, 1, 75, 73, 1, 75, 74, 1, 75, 75,
                    1, 75, 76, 1, 75, 77, 1, 75, 78, 1, 75, 79, 1, 75, 80, 1, 75, 81, 1,
                    75, 2, 1, 76, 3, 1, 76, 4, 1, 76, 5, 1, 76, 6, 1, 76, 7, 1, 76, 10,
                    1, 76, 12, 1, 76, 13, 1, 76, 14, 1, 76, 15, 1, 76, 16, 1, 76, 18, 1,
                    76, 28, 1, 76, 29, 1, 76, 31, 1, 76, 33, 1, 76, 34, 1, 76, 35, 1, 76,
                    36, 1, 76, 37, 1, 76, 39, 1, 76, 40, 1, 76, 41, 1, 76, 42, 1, 76, 59,
                    1, 76, 60, 1, 76, 61, 1, 76, 63, 1, 76, 64, 1, 76, 65, 1, 76, 71, 1,
                    76, 72, 1, 76, 73, 1, 76, 74, 1, 76, 75, 1, 76, 76, 1, 76, 77, 1, 76,
                    78, 1, 76, 79, 1, 76, 80, 1, 76, 81, 1, 76, 34, 1, 73, 35, 1, 73, 36,
                    1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1,
                    73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67,
                    35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72,
                    1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1,
                    68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68,
                    73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36,
                    1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1,
                    69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70,
                    37, 1, 70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
                    71, 59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71,
                    75, 1, 71, 76, 1, 71, 2, 1, 85, 3, 1, 85, 4, 1, 85, 5, 1, 85, 6, 1,
                    85, 7, 1, 85, 10, 1, 85, 12, 1, 85, 13, 1, 85, 14, 1, 85, 15, 1, 85,
                    16, 1, 85, 18, 1, 85, 28, 1, 85, 29, 1, 85, 31, 1, 85, 33, 1, 85, 34,
                    1, 85, 35, 1, 85, 36, 1, 85, 37, 1, 85, 39, 1, 85, 40, 1, 85, 41, 1,
                    85, 42, 1, 85, 58, 1, 85, 59, 1, 85, 60, 1, 85, 61, 1, 85, 62, 1, 85,
                    63, 1, 85, 64, 1, 85, 65, 1, 85, 67, 1, 85, 71, 1, 85, 72, 1, 85, 73,
                    1, 85, 74, 1, 85, 75, 1, 85, 76, 1, 85, 77, 1, 85, 78, 1, 85, 79, 1,
                    85, 80, 1, 85, 81, 1, 85, 2, 1, 93, 3, 1, 93, 4, 1, 93, 5, 1, 93, 6,
                    1, 93, 7, 1, 93, 10, 1, 93, 12, 1, 93, 13, 1, 93, 14, 1, 93, 15, 1,
                    93, 16, 1, 93, 18, 1, 93, 28, 1, 93, 29, 1, 93, 31, 1, 93, 33, 1, 93,
                    34, 1, 93, 35, 1, 93, 36, 1, 93, 37, 1, 93, 39, 1, 93, 40, 1, 93, 41,
                    1, 93, 42, 1, 93, 58, 1, 93, 59, 1, 93, 60, 1, 93, 61, 1, 93, 62, 1,
                    93, 63, 1, 93, 64, 1, 93, 65, 1, 93, 67, 1, 93, 71, 1, 93, 72, 1, 93,
                    73, 1, 93, 74, 1, 93, 75, 1, 93, 76, 1, 93, 77, 1, 93, 78, 1, 93, 79,
                    1, 93, 80, 1, 93, 81, 1, 93, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 59, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67,
                    76, 1, 67, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 71,
                    1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1,
                    73, 78, 1, 73, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68,
                    71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34,
                    1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 71, 1, 69, 72, 1,
                    69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70,
                    36, 1, 70, 37, 1, 70, 59, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
                    71, 59, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71,
                    76, 1, 71, 34, 1, 65, 35, 1, 65, 63, 1, 65, 2, 1, 79, 3, 1, 79, 4, 1,
                    79, 5, 1, 79, 6, 1, 79, 7, 1, 79, 10, 1, 79, 12, 1, 79, 13, 1, 79,
                    14, 1, 79, 15, 1, 79, 16, 1, 79, 18, 1, 79, 28, 1, 79, 29, 1, 79, 31,
                    1, 79, 33, 1, 79, 34, 1, 79, 35, 1, 79, 36, 1, 79, 37, 1, 79, 39, 1,
                    79, 40, 1, 79, 41, 1, 79, 42, 1, 79, 59, 1, 79, 60, 1, 79, 61, 1, 79,
                    63, 1, 79, 64, 1, 79, 65, 1, 79, 71, 1, 79, 72, 1, 79, 73, 1, 79, 74,
                    1, 79, 75, 1, 79, 76, 1, 79, 77, 1, 79, 78, 1, 79, 79, 1, 79, 80, 1,
                    79, 81, 1, 79, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 63, 1, 66,
                    71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34,
                    1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 63, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    35, 1, 64, 63, 1, 64, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 63,
                    1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1,
                    67, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 63, 1, 73, 71, 1, 73,
                    72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78,
                    1, 73, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 63, 1, 68, 71, 1,
                    68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69,
                    35, 1, 69, 36, 1, 69, 37, 1, 69, 63, 1, 69, 71, 1, 69, 72, 1, 69, 73,
                    1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 63, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70,
                    75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 63,
                    1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1,
                    71, 2, 1, 84, 3, 1, 84, 4, 1, 84, 5, 1, 84, 6, 1, 84, 7, 1, 84, 10,
                    1, 84, 12, 1, 84, 13, 1, 84, 14, 1, 84, 15, 1, 84, 16, 1, 84, 18, 1,
                    84, 28, 1, 84, 29, 1, 84, 31, 1, 84, 33, 1, 84, 34, 1, 84, 35, 1, 84,
                    36, 1, 84, 37, 1, 84, 39, 1, 84, 40, 1, 84, 41, 1, 84, 42, 1, 84, 58,
                    1, 84, 59, 1, 84, 60, 1, 84, 61, 1, 84, 62, 1, 84, 63, 1, 84, 64, 1,
                    84, 65, 1, 84, 67, 1, 84, 71, 1, 84, 72, 1, 84, 73, 1, 84, 74, 1, 84,
                    75, 1, 84, 76, 1, 84, 77, 1, 84, 78, 1, 84, 79, 1, 84, 80, 1, 84, 81,
                    1, 84, 2, 1, 83, 3, 1, 83, 4, 1, 83, 5, 1, 83, 6, 1, 83, 7, 1, 83,
                    10, 1, 83, 12, 1, 83, 13, 1, 83, 14, 1, 83, 15, 1, 83, 16, 1, 83, 18,
                    1, 83, 28, 1, 83, 29, 1, 83, 31, 1, 83, 33, 1, 83, 34, 1, 83, 35, 1,
                    83, 36, 1, 83, 37, 1, 83, 39, 1, 83, 40, 1, 83, 41, 1, 83, 42, 1, 83,
                    58, 1, 83, 59, 1, 83, 60, 1, 83, 61, 1, 83, 62, 1, 83, 63, 1, 83, 64,
                    1, 83, 65, 1, 83, 67, 1, 83, 71, 1, 83, 72, 1, 83, 73, 1, 83, 74, 1,
                    83, 75, 1, 83, 76, 1, 83, 77, 1, 83, 78, 1, 83, 79, 1, 83, 80, 1, 83,
                    81, 1, 83, 63, 1, 187, 63, 1, 121, 64, 1, 121, 35, 1, 64, 63, 1, 64,
                    64, 1, 64, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 63, 1, 66, 64,
                    1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1,
                    66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 63, 1, 72, 64, 1, 72,
                    71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77,
                    1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 63, 1,
                    73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73,
                    76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37,
                    1, 67, 63, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1,
                    67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68,
                    63, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75,
                    1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 63, 1,
                    69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69,
                    76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 63, 1, 70, 64,
                    1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1,
                    70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 63, 1, 71, 64, 1, 71,
                    71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 2,
                    1, 94, 3, 1, 94, 4, 1, 94, 5, 1, 94, 6, 1, 94, 7, 1, 94, 10, 1, 94,
                    12, 1, 94, 13, 1, 94, 14, 1, 94, 15, 1, 94, 16, 1, 94, 18, 1, 94, 28,
                    1, 94, 29, 1, 94, 31, 1, 94, 33, 1, 94, 34, 1, 94, 35, 1, 94, 36, 1,
                    94, 37, 1, 94, 39, 1, 94, 40, 1, 94, 41, 1, 94, 42, 1, 94, 58, 1, 94,
                    59, 1, 94, 60, 1, 94, 61, 1, 94, 62, 1, 94, 63, 1, 94, 64, 1, 94, 65,
                    1, 94, 67, 1, 94, 71, 1, 94, 72, 1, 94, 73, 1, 94, 74, 1, 94, 75, 1,
                    94, 76, 1, 94, 77, 1, 94, 78, 1, 94, 79, 1, 94, 80, 1, 94, 81, 1, 94,
                    2, 1, 77, 3, 1, 77, 4, 1, 77, 5, 1, 77, 6, 1, 77, 7, 1, 77, 10, 1,
                    77, 12, 1, 77, 13, 1, 77, 14, 1, 77, 15, 1, 77, 16, 1, 77, 18, 1, 77,
                    28, 1, 77, 29, 1, 77, 31, 1, 77, 33, 1, 77, 34, 1, 77, 35, 1, 77, 36,
                    1, 77, 37, 1, 77, 39, 1, 77, 40, 1, 77, 41, 1, 77, 42, 1, 77, 59, 1,
                    77, 60, 1, 77, 61, 1, 77, 63, 1, 77, 64, 1, 77, 65, 1, 77, 71, 1, 77,
                    72, 1, 77, 73, 1, 77, 74, 1, 77, 75, 1, 77, 76, 1, 77, 77, 1, 77, 78,
                    1, 77, 79, 1, 77, 80, 1, 77, 81, 1, 77, 42, 1, 184, 34, 1, 65, 35, 1,
                    65, 42, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 42, 1, 66,
                    71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34,
                    1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 42, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 42, 1, 73, 71, 1, 73, 72,
                    1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1,
                    73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 42, 1, 67, 71, 1, 67,
                    72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35,
                    1, 68, 36, 1, 68, 37, 1, 68, 42, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1,
                    68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69,
                    37, 1, 69, 42, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75,
                    1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 42, 1,
                    70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70,
                    34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 42, 1, 71, 71, 1, 71, 72,
                    1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 42, 1,
                    64, 34, 1, 65, 35, 1, 65, 40, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66,
                    37, 1, 66, 40, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75,
                    1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 40, 1,
                    72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72,
                    77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 40,
                    1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1,
                    73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67,
                    40, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
                    1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 40, 1, 68, 71, 1,
                    68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69,
                    35, 1, 69, 36, 1, 69, 37, 1, 69, 40, 1, 69, 71, 1, 69, 72, 1, 69, 73,
                    1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 40, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70,
                    75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 40,
                    1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1,
                    71, 35, 1, 64, 40, 1, 64, 39, 1, 82, 41, 1, 82, 42, 1, 82, 34, 1, 65,
                    35, 1, 65, 39, 1, 65, 41, 1, 65, 42, 1, 65, 34, 1, 66, 35, 1, 66, 36,
                    1, 66, 37, 1, 66, 39, 1, 66, 41, 1, 66, 42, 1, 66, 71, 1, 66, 72, 1,
                    66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72,
                    36, 1, 72, 37, 1, 72, 39, 1, 72, 41, 1, 72, 42, 1, 72, 71, 1, 72, 72,
                    1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1,
                    72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 39, 1, 73, 41, 1, 73,
                    42, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76,
                    1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 39, 1, 67, 41, 1, 67, 42, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67,
                    74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37,
                    1, 68, 39, 1, 68, 41, 1, 68, 42, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1,
                    68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69,
                    37, 1, 69, 39, 1, 69, 41, 1, 69, 42, 1, 69, 71, 1, 69, 72, 1, 69, 73,
                    1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 39, 1, 70, 41, 1, 70, 42, 1, 70, 71, 1, 70, 72, 1, 70,
                    73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36,
                    1, 71, 37, 1, 71, 39, 1, 71, 41, 1, 71, 42, 1, 71, 71, 1, 71, 72, 1,
                    71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 39, 1, 64,
                    41, 1, 64, 42, 1, 64, 2, 1, 11, 3, 1, 11, 10, 1, 11, 12, 1, 11, 13,
                    1, 11, 16, 1, 11, 59, 1, 11, 64, 1, 11, 65, 1, 11, 2, 1, 115, 3, 1,
                    115, 10, 1, 115, 12, 1, 115, 13, 1, 115, 16, 1, 115, 64, 1, 115, 65,
                    1, 115, 2, 1, 113, 3, 1, 113, 4, 1, 113, 5, 1, 113, 6, 1, 113, 7, 1,
                    113, 9, 1, 113, 10, 1, 113, 12, 1, 113, 13, 1, 113, 16, 1, 113, 59,
                    1, 113, 64, 1, 113, 65, 1, 113, 2, 1, 65, 3, 1, 65, 10, 1, 65, 12, 1,
                    65, 13, 1, 65, 16, 1, 65, 18, 1, 65, 34, 1, 65, 35, 1, 65, 64, 1, 65,
                    65, 1, 65, 2, 1, 66, 3, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1, 66, 16,
                    1, 66, 18, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 64, 1,
                    66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66,
                    76, 1, 66, 2, 1, 72, 3, 1, 72, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16,
                    1, 72, 18, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1,
                    72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72,
                    76, 1, 72, 77, 1, 72, 78, 1, 72, 2, 1, 73, 3, 1, 73, 10, 1, 73, 12,
                    1, 73, 13, 1, 73, 16, 1, 73, 18, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1,
                    73, 37, 1, 73, 64, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73,
                    74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 2, 1, 67, 3,
                    1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 18, 1, 67, 34, 1,
                    67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71, 1, 67,
                    72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 2, 1, 68, 3,
                    1, 68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 18, 1, 68, 34, 1,
                    68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68,
                    72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 2, 1, 69, 3,
                    1, 69, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69, 18, 1, 69, 34, 1,
                    69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1, 69,
                    72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 2, 1, 70, 3,
                    1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70, 18, 1, 70, 34, 1,
                    70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70, 65, 1, 70, 71, 1, 70,
                    72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 2, 1, 71, 3,
                    1, 71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 18, 1, 71, 34, 1,
                    71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71,
                    72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 2, 1, 64, 3,
                    1, 64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 18, 1, 64, 35, 1,
                    64, 64, 1, 64, 65, 1, 64, 2, 1, 12, 3, 1, 12, 10, 1, 12, 12, 1, 12,
                    13, 1, 12, 16, 1, 12, 59, 1, 12, 64, 1, 12, 65, 1, 12, 3, 1, 102, 10,
                    1, 102, 12, 1, 102, 13, 1, 102, 16, 1, 102, 65, 1, 102, 3, 1, 115, 4,
                    1, 115, 5, 1, 115, 6, 1, 115, 7, 1, 115, 9, 1, 115, 10, 1, 115, 12,
                    1, 115, 13, 1, 115, 16, 1, 115, 59, 1, 115, 65, 1, 115, 3, 1, 14, 4,
                    1, 14, 5, 1, 14, 6, 1, 14, 7, 1, 14, 9, 1, 14, 10, 1, 14, 12, 1, 14,
                    13, 1, 14, 16, 1, 14, 59, 1, 14, 65, 1, 14, 31, 1, 98, 32, 1, 98, 38,
                    1, 98, 53, 1, 98, 54, 1, 98, 55, 1, 98, 56, 1, 98, 57, 1, 98, 58, 1,
                    98, 62, 1, 98, 79, 1, 98, 2, 1, 115, 3, 1, 115, 10, 1, 115, 12, 1,
                    115, 13, 1, 115, 16, 1, 115, 59, 1, 115, 64, 1, 115, 2, 1, 65, 3, 1,
                    65, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 18, 1, 65, 34, 1, 65,
                    35, 1, 65, 59, 1, 65, 64, 1, 65, 2, 1, 66, 3, 1, 66, 10, 1, 66, 12,
                    1, 66, 13, 1, 66, 16, 1, 66, 18, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1,
                    66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66,
                    74, 1, 66, 75, 1, 66, 76, 1, 66, 2, 1, 72, 3, 1, 72, 10, 1, 72, 12,
                    1, 72, 13, 1, 72, 16, 1, 72, 18, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1,
                    72, 37, 1, 72, 59, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72,
                    74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 2, 1, 73, 3,
                    1, 73, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 18, 1, 73, 34, 1,
                    73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73,
                    72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78,
                    1, 73, 2, 1, 67, 3, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1,
                    67, 18, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67,
                    64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
                    1, 67, 2, 1, 68, 3, 1, 68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1,
                    68, 18, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68,
                    64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76,
                    1, 68, 2, 1, 69, 3, 1, 69, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1,
                    69, 18, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69,
                    64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76,
                    1, 69, 2, 1, 70, 3, 1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1,
                    70, 18, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70,
                    64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76,
                    1, 70, 2, 1, 71, 3, 1, 71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1,
                    71, 18, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71,
                    64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76,
                    1, 71, 2, 1, 64, 3, 1, 64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1,
                    64, 18, 1, 64, 35, 1, 64, 59, 1, 64, 64, 1, 64, 3, 1, 102, 10, 1,
                    102, 12, 1, 102, 13, 1, 102, 16, 1, 102, 59, 1, 102, 3, 1, 15, 4, 1,
                    15, 5, 1, 15, 6, 1, 15, 7, 1, 15, 9, 1, 15, 10, 1, 15, 12, 1, 15, 13,
                    1, 15, 16, 1, 15, 59, 1, 15, 65, 1, 15, 3, 1, 119, 10, 1, 119, 12, 1,
                    119, 13, 1, 119, 16, 1, 119, 59, 1, 119, 55, 1, 17, 58, 1, 17, 55, 1,
                    18, 58, 1, 18, 55, 1, 19, 58, 1, 19, 55, 1, 20, 58, 1, 20, 55, 1, 21,
                    58, 1, 21, 55, 1, 22, 58, 1, 22, 3, 1, 16, 4, 1, 16, 5, 1, 16, 6, 1,
                    16, 7, 1, 16, 10, 1, 16, 12, 1, 16, 13, 1, 16, 16, 1, 16, 59, 1, 16,
                    3, 1, 65, 4, 1, 65, 5, 1, 65, 6, 1, 65, 7, 1, 65, 10, 1, 65, 12, 1,
                    65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65, 3, 1, 66,
                    4, 1, 66, 5, 1, 66, 6, 1, 66, 7, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1,
                    66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66,
                    71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 3,
                    1, 72, 4, 1, 72, 5, 1, 72, 6, 1, 72, 7, 1, 72, 10, 1, 72, 12, 1, 72,
                    13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59,
                    1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1,
                    72, 77, 1, 72, 78, 1, 72, 3, 1, 73, 4, 1, 73, 5, 1, 73, 6, 1, 73, 7,
                    1, 73, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1,
                    73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73,
                    74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 3, 1, 67, 4,
                    1, 67, 5, 1, 67, 6, 1, 67, 7, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67,
                    16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 71,
                    1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 3, 1,
                    68, 4, 1, 68, 5, 1, 68, 6, 1, 68, 7, 1, 68, 10, 1, 68, 12, 1, 68, 13,
                    1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1,
                    68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68,
                    3, 1, 69, 4, 1, 69, 5, 1, 69, 6, 1, 69, 7, 1, 69, 10, 1, 69, 12, 1,
                    69, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69,
                    59, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76,
                    1, 69, 3, 1, 70, 4, 1, 70, 5, 1, 70, 6, 1, 70, 7, 1, 70, 10, 1, 70,
                    12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37,
                    1, 70, 59, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1,
                    70, 76, 1, 70, 3, 1, 71, 4, 1, 71, 5, 1, 71, 6, 1, 71, 7, 1, 71, 10,
                    1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1,
                    71, 37, 1, 71, 59, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71,
                    75, 1, 71, 76, 1, 71, 3, 1, 64, 4, 1, 64, 5, 1, 64, 6, 1, 64, 7, 1,
                    64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64,
                    3, 1, 118, 10, 1, 118, 12, 1, 118, 13, 1, 118, 16, 1, 118, 59, 1,
                    118, 3, 1, 13, 10, 1, 13, 12, 1, 13, 13, 1, 13, 16, 1, 13, 59, 1, 13,
                    65, 1, 13, 10, 1, 104, 12, 1, 104, 13, 1, 104, 16, 1, 104, 59, 1,
                    104, 10, 1, 23, 12, 1, 23, 13, 1, 23, 16, 1, 23, 59, 1, 23, 10, 1,
                    65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65,
                    10, 1, 66, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36,
                    1, 66, 37, 1, 66, 59, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1,
                    66, 75, 1, 66, 76, 1, 66, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72,
                    34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 71, 1, 72, 72,
                    1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1,
                    72, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73,
                    36, 1, 73, 37, 1, 73, 59, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74,
                    1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 10, 1, 67, 12, 1,
                    67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67,
                    59, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
                    1, 67, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1,
                    68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68,
                    74, 1, 68, 75, 1, 68, 76, 1, 68, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16,
                    1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 71, 1,
                    69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 10, 1, 70,
                    12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37,
                    1, 70, 59, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1,
                    70, 76, 1, 70, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71,
                    35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 71, 1, 71, 72, 1, 71, 73,
                    1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 10, 1, 64, 12, 1, 64, 13, 1,
                    64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 12, 1, 106, 13, 1, 106, 16, 1,
                    106, 59, 1, 106, 12, 1, 120, 13, 1, 120, 16, 1, 120, 59, 1, 120, 64,
                    1, 120, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1,
                    65, 64, 1, 65, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66,
                    36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73,
                    1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 12, 1, 72, 13, 1, 72, 16, 1,
                    72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1, 72,
                    71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77,
                    1, 72, 78, 1, 72, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1,
                    73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73,
                    73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 12,
                    1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67,
                    75, 1, 67, 76, 1, 67, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35,
                    1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1,
                    68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 12, 1, 69, 13, 1, 69,
                    16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64,
                    1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1,
                    69, 12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70,
                    37, 1, 70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1,
                    71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 64, 1, 71, 71, 1, 71,
                    72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 12, 1, 64, 13,
                    1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 64, 1, 64, 12, 1, 24, 13, 1,
                    24, 16, 1, 24, 59, 1, 24, 12, 1, 121, 13, 1, 121, 16, 1, 121, 59, 1,
                    121, 64, 1, 121, 13, 1, 108, 16, 1, 108, 59, 1, 108, 13, 1, 25, 16,
                    1, 25, 59, 1, 25, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1,
                    65, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66,
                    59, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76,
                    1, 66, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1,
                    72, 59, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72,
                    76, 1, 72, 77, 1, 72, 78, 1, 72, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35,
                    1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1,
                    73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 13, 1, 67,
                    16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 71,
                    1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 13, 1,
                    68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68,
                    71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 13,
                    1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1,
                    69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69,
                    13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59,
                    1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1,
                    70, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71,
                    59, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76,
                    1, 71, 13, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 16, 1, 110, 59, 1,
                    110, 16, 1, 125, 59, 1, 125, 64, 1, 125, 16, 1, 28, 59, 1, 28, 64, 1,
                    28, 65, 1, 28, 16, 1, 29, 59, 1, 29, 64, 1, 29, 65, 1, 29, 14, 1, 65,
                    15, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65, 64, 1, 65, 14,
                    1, 66, 15, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1,
                    66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66,
                    75, 1, 66, 76, 1, 66, 14, 1, 72, 15, 1, 72, 16, 1, 72, 34, 1, 72, 35,
                    1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    14, 1, 73, 15, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37,
                    1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1,
                    73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 14, 1, 67, 15, 1, 67,
                    16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64,
                    1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1,
                    67, 14, 1, 68, 15, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68,
                    37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74,
                    1, 68, 75, 1, 68, 76, 1, 68, 14, 1, 69, 15, 1, 69, 16, 1, 69, 34, 1,
                    69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69, 71, 1, 69,
                    72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 14, 1, 70, 15,
                    1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1,
                    70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70,
                    76, 1, 70, 14, 1, 71, 15, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36,
                    1, 71, 37, 1, 71, 59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1,
                    71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 14, 1, 64, 15, 1, 64, 16, 1, 64,
                    35, 1, 64, 59, 1, 64, 64, 1, 64, 16, 1, 27, 59, 1, 27, 64, 1, 27, 65,
                    1, 27, 16, 1, 26, 59, 1, 26, 59, 1, 112, 65, 1, 112, 59, 1, 128, 65,
                    1, 128, 59, 1, 126, 65, 1, 126, 59, 1, 30, 65, 1, 30, 59, 1, 10, 65,
                    1, 10, 3, 1, 119, 10, 1, 119, 12, 1, 119, 13, 1, 119, 16, 1, 119, 65,
                    1, 119, 3, 1, 16, 4, 1, 16, 5, 1, 16, 6, 1, 16, 7, 1, 16, 10, 1, 16,
                    12, 1, 16, 13, 1, 16, 16, 1, 16, 65, 1, 16, 3, 1, 65, 4, 1, 65, 5, 1,
                    65, 6, 1, 65, 7, 1, 65, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1, 65,
                    34, 1, 65, 35, 1, 65, 65, 1, 65, 3, 1, 66, 4, 1, 66, 5, 1, 66, 6, 1,
                    66, 7, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66,
                    35, 1, 66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73,
                    1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 3, 1, 72, 4, 1, 72, 5, 1, 72,
                    6, 1, 72, 7, 1, 72, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72, 34,
                    1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    3, 1, 73, 4, 1, 73, 5, 1, 73, 6, 1, 73, 7, 1, 73, 10, 1, 73, 12, 1,
                    73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73,
                    65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76,
                    1, 73, 77, 1, 73, 78, 1, 73, 3, 1, 67, 4, 1, 67, 5, 1, 67, 6, 1, 67,
                    7, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35,
                    1, 67, 36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1,
                    67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 3, 1, 68, 4, 1, 68, 5, 1, 68, 6,
                    1, 68, 7, 1, 68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1,
                    68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68,
                    73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 3, 1, 69, 4, 1, 69, 5, 1,
                    69, 6, 1, 69, 7, 1, 69, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69,
                    34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 65, 1, 69, 71, 1, 69, 72,
                    1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 3, 1, 70, 4, 1,
                    70, 5, 1, 70, 6, 1, 70, 7, 1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70,
                    16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71,
                    1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 3, 1,
                    71, 4, 1, 71, 5, 1, 71, 6, 1, 71, 7, 1, 71, 10, 1, 71, 12, 1, 71, 13,
                    1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 65, 1,
                    71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71,
                    3, 1, 64, 4, 1, 64, 5, 1, 64, 6, 1, 64, 7, 1, 64, 10, 1, 64, 12, 1,
                    64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 65, 1, 64, 3, 1, 118, 10, 1,
                    118, 12, 1, 118, 13, 1, 118, 16, 1, 118, 65, 1, 118, 10, 1, 104, 12,
                    1, 104, 13, 1, 104, 16, 1, 104, 65, 1, 104, 10, 1, 23, 12, 1, 23, 13,
                    1, 23, 16, 1, 23, 65, 1, 23, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1,
                    65, 34, 1, 65, 35, 1, 65, 65, 1, 65, 10, 1, 66, 12, 1, 66, 13, 1, 66,
                    16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71,
                    1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 10, 1,
                    72, 12, 1, 72, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72,
                    37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75,
                    1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 10, 1, 73, 12, 1, 73, 13, 1,
                    73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 65, 1, 73,
                    71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77,
                    1, 73, 78, 1, 73, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1,
                    67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67,
                    73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 10, 1, 68, 12, 1, 68, 13,
                    1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 65, 1,
                    68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68,
                    10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36,
                    1, 69, 37, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1,
                    69, 75, 1, 69, 76, 1, 69, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70,
                    34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71, 1, 70, 72,
                    1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 10, 1, 71, 12, 1,
                    71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71,
                    65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76,
                    1, 71, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 65, 1,
                    64, 12, 1, 106, 13, 1, 106, 16, 1, 106, 65, 1, 106, 12, 1, 120, 13,
                    1, 120, 16, 1, 120, 64, 1, 120, 65, 1, 120, 12, 1, 65, 13, 1, 65, 16,
                    1, 65, 34, 1, 65, 35, 1, 65, 64, 1, 65, 65, 1, 65, 12, 1, 66, 13, 1,
                    66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 64, 1, 66,
                    65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76,
                    1, 66, 12, 1, 72, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1,
                    72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72,
                    74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 12, 1, 73, 13,
                    1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64, 1,
                    73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73,
                    76, 1, 73, 77, 1, 73, 78, 1, 73, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34,
                    1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71, 1,
                    67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 12, 1, 68,
                    13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 64,
                    1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1,
                    68, 76, 1, 68, 12, 1, 69, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69,
                    36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73,
                    1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 12, 1, 70, 13, 1, 70, 16, 1,
                    70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70, 65, 1, 70,
                    71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 12,
                    1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
                    71, 64, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71,
                    75, 1, 71, 76, 1, 71, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 64,
                    1, 64, 65, 1, 64, 12, 1, 24, 13, 1, 24, 16, 1, 24, 65, 1, 24, 12, 1,
                    121, 13, 1, 121, 16, 1, 121, 64, 1, 121, 65, 1, 121, 13, 1, 108, 16,
                    1, 108, 65, 1, 108, 13, 1, 25, 16, 1, 25, 65, 1, 25, 13, 1, 65, 16,
                    1, 65, 34, 1, 65, 35, 1, 65, 65, 1, 65, 13, 1, 66, 16, 1, 66, 34, 1,
                    66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66,
                    73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 13, 1, 72, 16, 1, 72, 34,
                    1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 65,
                    1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1,
                    73, 77, 1, 73, 78, 1, 73, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67,
                    36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74,
                    1, 67, 75, 1, 67, 76, 1, 67, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1,
                    68, 36, 1, 68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68,
                    74, 1, 68, 75, 1, 68, 76, 1, 68, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35,
                    1, 69, 36, 1, 69, 37, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1,
                    69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 13, 1, 70, 16, 1, 70, 34, 1, 70,
                    35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73,
                    1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 13, 1, 71, 16, 1, 71, 34, 1,
                    71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71,
                    73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 13, 1, 64, 16, 1, 64, 35,
                    1, 64, 65, 1, 64, 16, 1, 110, 65, 1, 110, 16, 1, 125, 64, 1, 125, 65,
                    1, 125, 14, 1, 65, 15, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 64, 1,
                    65, 65, 1, 65, 14, 1, 66, 15, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66,
                    36, 1, 66, 37, 1, 66, 64, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73,
                    1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 14, 1, 72, 15, 1, 72, 16, 1,
                    72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72,
                    71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77,
                    1, 72, 78, 1, 72, 14, 1, 73, 15, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1,
                    73, 36, 1, 73, 37, 1, 73, 64, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73,
                    73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 14,
                    1, 67, 15, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 64, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67,
                    75, 1, 67, 76, 1, 67, 14, 1, 68, 15, 1, 68, 16, 1, 68, 34, 1, 68, 35,
                    1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1,
                    68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 14, 1, 69, 15, 1, 69,
                    16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65,
                    1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1,
                    69, 14, 1, 70, 15, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70,
                    37, 1, 70, 64, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 14, 1, 71, 15, 1, 71, 16, 1, 71, 34, 1,
                    71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71,
                    72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 14, 1, 64, 15,
                    1, 64, 16, 1, 64, 35, 1, 64, 64, 1, 64, 65, 1, 64, 16, 1, 26, 65, 1,
                    26, 21, 1, 133, 21, 1, 131, 59, 1, 130, 64, 1, 130, 64, 1, 32, 65, 1,
                    32, 65, 1, 31, 3, 1, 34, 64, 1, 34, 65, 1, 34, 3, 1, 65, 34, 1, 65,
                    35, 1, 65, 64, 1, 65, 65, 1, 65, 3, 1, 66, 34, 1, 66, 35, 1, 66, 36,
                    1, 66, 37, 1, 66, 64, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1,
                    66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 3, 1, 72, 34, 1, 72, 35, 1, 72,
                    36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73,
                    1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 3, 1,
                    73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64, 1, 73, 65, 1, 73,
                    71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77,
                    1, 73, 78, 1, 73, 3, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 64, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67,
                    75, 1, 67, 76, 1, 67, 3, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37,
                    1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1,
                    68, 75, 1, 68, 76, 1, 68, 3, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69,
                    37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74,
                    1, 69, 75, 1, 69, 76, 1, 69, 3, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 64, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70,
                    74, 1, 70, 75, 1, 70, 76, 1, 70, 3, 1, 71, 34, 1, 71, 35, 1, 71, 36,
                    1, 71, 37, 1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1,
                    71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 3, 1, 64, 35, 1, 64, 64, 1, 64,
                    65, 1, 64, 65, 1, 104, 65, 1, 23, 34, 1, 65, 35, 1, 65, 65, 1, 65,
                    34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72,
                    1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1,
                    72, 36, 1, 72, 37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72,
                    74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35,
                    1, 73, 36, 1, 73, 37, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1,
                    73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67,
                    35, 1, 67, 36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73,
                    1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1,
                    68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68,
                    75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 65,
                    1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1,
                    69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71, 1, 70,
                    72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35,
                    1, 71, 36, 1, 71, 37, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1,
                    71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 65, 1, 64, 65, 1, 33,
                    65, 1, 104, 65, 1, 35, 27, 1, 145, 28, 1, 49, 29, 1, 49, 31, 1, 49,
                    33, 1, 49, 59, 1, 49, 60, 1, 49, 61, 1, 49, 64, 1, 49, 65, 1, 49, 70,
                    1, 49, 28, 1, 51, 29, 1, 51, 31, 1, 51, 33, 1, 51, 59, 1, 51, 60, 1,
                    51, 61, 1, 51, 64, 1, 51, 65, 1, 51, 70, 1, 51, 59, 1, 162, 64, 1,
                    162, 28, 1, 50, 29, 1, 50, 31, 1, 50, 33, 1, 50, 59, 1, 50, 60, 1,
                    50, 61, 1, 50, 64, 1, 50, 65, 1, 50, 70, 1, 50, 59, 1, 143, 64, 1,
                    143, 28, 1, 40, 29, 1, 40, 31, 1, 40, 33, 1, 40, 59, 1, 40, 64, 1,
                    40, 28, 1, 38, 29, 1, 38, 31, 1, 38, 33, 1, 38, 59, 1, 38, 64, 1, 38,
                    28, 1, 39, 29, 1, 39, 31, 1, 39, 33, 1, 39, 59, 1, 39, 64, 1, 39, 28,
                    1, 41, 29, 1, 41, 31, 1, 41, 33, 1, 41, 59, 1, 41, 64, 1, 41, 28, 1,
                    65, 29, 1, 65, 31, 1, 65, 33, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65,
                    64, 1, 65, 28, 1, 66, 29, 1, 66, 31, 1, 66, 33, 1, 66, 34, 1, 66, 35,
                    1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1,
                    66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 28, 1, 72, 29, 1, 72,
                    31, 1, 72, 33, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59,
                    1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1,
                    72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 28, 1, 73, 29, 1, 73, 31, 1, 73,
                    33, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64,
                    1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1,
                    73, 77, 1, 73, 78, 1, 73, 28, 1, 67, 29, 1, 67, 31, 1, 67, 33, 1, 67,
                    34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71,
                    1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 28, 1,
                    68, 29, 1, 68, 31, 1, 68, 33, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68,
                    37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74,
                    1, 68, 75, 1, 68, 76, 1, 68, 28, 1, 69, 29, 1, 69, 31, 1, 69, 33, 1,
                    69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69,
                    71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 28,
                    1, 70, 29, 1, 70, 31, 1, 70, 33, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70,
                    74, 1, 70, 75, 1, 70, 76, 1, 70, 28, 1, 71, 29, 1, 71, 31, 1, 71, 33,
                    1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 64, 1,
                    71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71,
                    28, 1, 64, 29, 1, 64, 31, 1, 64, 33, 1, 64, 35, 1, 64, 59, 1, 64, 64,
                    1, 64, 59, 1, 142, 64, 1, 142, 59, 1, 37, 64, 1, 37, 65, 1, 36, 65,
                    1, 42, 55, 1, 154, 59, 1, 149, 59, 1, 148, 55, 1, 154, 59, 1, 44, 64,
                    1, 44, 60, 1, 152, 60, 1, 150, 61, 1, 169, 55, 1, 154, 70, 1, 172,
                    70, 1, 170, 31, 1, 53, 32, 1, 53, 38, 1, 53, 46, 1, 53, 48, 1, 53,
                    49, 1, 53, 50, 1, 53, 51, 1, 53, 52, 1, 53, 53, 1, 53, 54, 1, 53, 55,
                    1, 53, 56, 1, 53, 57, 1, 53, 58, 1, 53, 61, 1, 53, 62, 1, 53, 34, 1,
                    65, 35, 1, 65, 60, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66,
                    60, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76,
                    1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 60, 1, 72, 71, 1,
                    72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72,
                    78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 60, 1, 73, 71,
                    1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1,
                    73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 60, 1, 67,
                    71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34,
                    1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 60, 1, 68, 71, 1, 68, 72, 1,
                    68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69,
                    36, 1, 69, 37, 1, 69, 60, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74,
                    1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1,
                    70, 60, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70,
                    76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 60, 1, 71, 71,
                    1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1,
                    64, 60, 1, 64, 31, 1, 56, 32, 1, 56, 38, 1, 56, 46, 1, 56, 48, 1, 56,
                    49, 1, 56, 50, 1, 56, 51, 1, 56, 52, 1, 56, 53, 1, 56, 54, 1, 56, 55,
                    1, 56, 56, 1, 56, 57, 1, 56, 58, 1, 56, 61, 1, 56, 62, 1, 56, 65, 1,
                    179, 65, 1, 178, 31, 1, 58, 32, 1, 58, 38, 1, 58, 46, 1, 58, 48, 1,
                    58, 49, 1, 58, 50, 1, 58, 51, 1, 58, 52, 1, 58, 53, 1, 58, 54, 1, 58,
                    55, 1, 58, 56, 1, 58, 57, 1, 58, 58, 1, 58, 61, 1, 58, 62, 1, 58, 69,
                    1, 61, 82, 1, 61, 69, 1, 62, 82, 1, 62, 61, 1, 60, 64, 1, 60, 34, 1,
                    65, 35, 1, 65, 61, 1, 65, 64, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66,
                    37, 1, 66, 61, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74,
                    1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1,
                    72, 61, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72,
                    75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36,
                    1, 73, 37, 1, 73, 61, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1,
                    73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67,
                    35, 1, 67, 36, 1, 67, 37, 1, 67, 61, 1, 67, 64, 1, 67, 71, 1, 67, 72,
                    1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1,
                    68, 36, 1, 68, 37, 1, 68, 61, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68,
                    73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36,
                    1, 69, 37, 1, 69, 61, 1, 69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1,
                    69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70,
                    37, 1, 70, 61, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
                    71, 61, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71,
                    75, 1, 71, 76, 1, 71, 35, 1, 64, 61, 1, 64, 64, 1, 64, 69, 1, 63, 82,
                    1, 63, 31, 1, 57, 32, 1, 57, 38, 1, 57, 46, 1, 57, 48, 1, 57, 49, 1,
                    57, 50, 1, 57, 51, 1, 57, 52, 1, 57, 53, 1, 57, 54, 1, 57, 55, 1, 57,
                    56, 1, 57, 57, 1, 57, 58, 1, 57, 61, 1, 57, 62, 1, 57, 31, 1, 59, 32,
                    1, 59, 38, 1, 59, 46, 1, 59, 48, 1, 59, 49, 1, 59, 50, 1, 59, 51, 1,
                    59, 52, 1, 59, 53, 1, 59, 54, 1, 59, 55, 1, 59, 56, 1, 59, 57, 1, 59,
                    58, 1, 59, 61, 1, 59, 62, 1, 59, 61, 1, 168, 0, 1, 52, 19, 1, 52, 22,
                    1, 52, 24, 1, 52, 25, 1, 52, 31, 1, 52, 32, 1, 52, 38, 1, 52, 41, 1,
                    52, 43, 1, 52, 44, 1, 52, 45, 1, 52, 46, 1, 52, 48, 1, 52, 49, 1, 52,
                    50, 1, 52, 51, 1, 52, 52, 1, 52, 53, 1, 52, 54, 1, 52, 55, 1, 52, 56,
                    1, 52, 57, 1, 52, 58, 1, 52, 61, 1, 52, 62, 1, 52, 85, 1, 52, 31, 1,
                    55, 32, 1, 55, 38, 1, 55, 46, 1, 55, 48, 1, 55, 49, 1, 55, 50, 1, 55,
                    51, 1, 55, 52, 1, 55, 53, 1, 55, 54, 1, 55, 55, 1, 55, 56, 1, 55, 57,
                    1, 55, 58, 1, 55, 61, 1, 55, 62, 1, 55, 31, 1, 175, 32, 1, 175, 38,
                    1, 175, 46, 1, 175, 48, 1, 175, 49, 1, 175, 50, 1, 175, 51, 1, 175,
                    52, 1, 175, 53, 1, 175, 54, 1, 175, 55, 1, 175, 56, 1, 175, 57, 1,
                    175, 58, 1, 175, 61, 1, 175, 62, 1, 175, 31, 1, 173, 32, 1, 173, 38,
                    1, 173, 46, 1, 173, 48, 1, 173, 49, 1, 173, 50, 1, 173, 51, 1, 173,
                    52, 1, 173, 53, 1, 173, 54, 1, 173, 55, 1, 173, 56, 1, 173, 57, 1,
                    173, 58, 1, 173, 61, 1, 173, 62, 1, 173, 31, 1, 54, 32, 1, 54, 38, 1,
                    54, 46, 1, 54, 48, 1, 54, 49, 1, 54, 50, 1, 54, 51, 1, 54, 52, 1, 54,
                    53, 1, 54, 54, 1, 54, 55, 1, 54, 56, 1, 54, 57, 1, 54, 58, 1, 54, 61,
                    1, 54, 62, 1, 54, 0, 1, 43, 19, 1, 43, 22, 1, 43, 24, 1, 43, 25, 1,
                    43, 43, 1, 43, 44, 1, 43, 45, 1, 43, 85, 1, 43, 61, 1, 158, 61, 1,
                    46, 64, 1, 46, 61, 1, 157, 0, 1, 45, 19, 1, 45, 22, 1, 45, 24, 1, 45,
                    25, 1, 45, 43, 1, 45, 44, 1, 45, 45, 1, 45, 85, 1, 45, 61, 1, 165,
                    64, 1, 165, 61, 1, 163, 64, 1, 163, 61, 1, 48, 64, 1, 48, 0, 1, 47,
                    19, 1, 47, 22, 1, 47, 24, 1, 47, 25, 1, 47, 43, 1, 47, 44, 1, 47, 45,
                    1, 47, 85, 1, 47, 0, 1, 1, 19, 1, 1, 22, 1, 1, 24, 1, 1, 25, 1, 1,
                    43, 1, 1, 44, 1, 1, 45, 1, 1, 85, 1, 1, 0, 1, 2, 19, 1, 2, 22, 1, 2,
                    24, 1, 2, 25, 1, 2, 43, 1, 2, 44, 1, 2, 45, 1, 2, 85, 1, 2, 0, 1, 3,
                    19, 1, 3, 22, 1, 3, 24, 1, 3, 25, 1, 3, 43, 1, 3, 44, 1, 3, 45, 1, 3,
                    85, 1, 3, 0, 1, 4, 19, 1, 4, 22, 1, 4, 24, 1, 4, 25, 1, 4, 43, 1, 4,
                    44, 1, 4, 45, 1, 4, 85, 1, 4, 0, 1, 5, 19, 1, 5, 22, 1, 5, 24, 1, 5,
                    25, 1, 5, 43, 1, 5, 44, 1, 5, 45, 1, 5, 85, 1, 5, 0, 1, 6, 19, 1, 6,
                    22, 1, 6, 24, 1, 6, 25, 1, 6, 43, 1, 6, 44, 1, 6, 45, 1, 6, 85, 1, 6,
                    0, 1, 7, 19, 1, 7, 22, 1, 7, 24, 1, 7, 25, 1, 7, 43, 1, 7, 44, 1, 7,
                    45, 1, 7, 85, 1, 7, 0, 1, 8, 19, 1, 8, 22, 1, 8, 24, 1, 8, 25, 1, 8,
                    43, 1, 8, 44, 1, 8, 45, 1, 8, 85, 1, 8, 0, 1, 9, 19, 1, 9, 22, 1, 9,
                    24, 1, 9, 25, 1, 9, 43, 1, 9, 44, 1, 9, 45, 1, 9, 85, 1, 9, 85, 1, 0,
                ];
                static REDUCE_OFFSETS: &[u32] = &[
                    0, 0, 0, 33, 33, 33, 168, 168, 168, 168, 171, 171, 171, 171, 297,
                    432, 567, 702, 837, 972, 972, 972, 975, 975, 975, 975, 984, 984, 984,
                    984, 984, 990, 993, 993, 1119, 1119, 1152, 1152, 1191, 1191, 1317,
                    1443, 1446, 1452, 1452, 1464, 1470, 1470, 1482, 1485, 1485, 1491,
                    1491, 1500, 1500, 1536, 1536, 1578, 1578, 1578, 1704, 1704, 1830,
                    1830, 1872, 1872, 1908, 1908, 1944, 1944, 1980, 1980, 2016, 2016,
                    2052, 2052, 2187, 2187, 2187, 2322, 2322, 2355, 2355, 2394, 2394,
                    2394, 2394, 2427, 2427, 2460, 2460, 2493, 2493, 2526, 2526, 2526,
                    2535, 2535, 2661, 2661, 2694, 2694, 2733, 2733, 2733, 2739, 2739,
                    2772, 2772, 2811, 2811, 2811, 2811, 2844, 2844, 2877, 2877, 2910,
                    2910, 2943, 3078, 3078, 3213, 3216, 3216, 3222, 3222, 3231, 3231,
                    3267, 3267, 3309, 3309, 3309, 3309, 3309, 3351, 3351, 3387, 3387,
                    3423, 3423, 3459, 3459, 3495, 3495, 3531, 3531, 3666, 3792, 3795,
                    3795, 3804, 3804, 3837, 3837, 3876, 3876, 3876, 3876, 3876, 3915,
                    3915, 3948, 3948, 3981, 3981, 4014, 4014, 4047, 4047, 4080, 4080,
                    4086, 4086, 4086, 4095, 4095, 4128, 4128, 4167, 4167, 4167, 4167,
                    4167, 4206, 4206, 4239, 4239, 4272, 4272, 4305, 4305, 4338, 4338,
                    4371, 4371, 4377, 4377, 4377, 4386, 4386, 4401, 4401, 4440, 4440,
                    4485, 4485, 4485, 4485, 4485, 4530, 4530, 4569, 4569, 4608, 4608,
                    4647, 4647, 4686, 4686, 4725, 4725, 4737, 4764, 4788, 4788, 4830,
                    4830, 4863, 4863, 4920, 4920, 4983, 4983, 4983, 4983, 4983, 5046,
                    5046, 5103, 5103, 5160, 5160, 5217, 5217, 5274, 5274, 5331, 5331,
                    5361, 5388, 5406, 5406, 5442, 5478, 5478, 5511, 5511, 5511, 5535,
                    5535, 5568, 5568, 5625, 5625, 5688, 5688, 5688, 5688, 5688, 5751,
                    5751, 5808, 5808, 5865, 5865, 5922, 5922, 5979, 5979, 6036, 6036,
                    6066, 6084, 6084, 6084, 6120, 6138, 6144, 6144, 6150, 6150, 6156,
                    6156, 6162, 6162, 6168, 6168, 6174, 6174, 6174, 6174, 6174, 6204,
                    6204, 6240, 6240, 6300, 6300, 6366, 6366, 6366, 6366, 6366, 6432,
                    6432, 6492, 6492, 6552, 6552, 6612, 6612, 6672, 6672, 6732, 6732,
                    6765, 6783, 6804, 6804, 6819, 6819, 6819, 6834, 6834, 6855, 6855,
                    6900, 6900, 6951, 6951, 6951, 6951, 6951, 7002, 7002, 7047, 7047,
                    7092, 7092, 7137, 7137, 7182, 7182, 7227, 7227, 7245, 7257, 7257,
                    7257, 7257, 7272, 7272, 7293, 7293, 7338, 7338, 7389, 7389, 7389,
                    7389, 7389, 7440, 7440, 7485, 7485, 7530, 7530, 7575, 7575, 7620,
                    7620, 7665, 7665, 7683, 7695, 7695, 7710, 7719, 7719, 7719, 7728,
                    7728, 7743, 7743, 7782, 7782, 7827, 7827, 7827, 7827, 7827, 7872,
                    7872, 7911, 7911, 7950, 7950, 7989, 7989, 8028, 8028, 8067, 8067,
                    8079, 8085, 8085, 8085, 8085, 8094, 8106, 8118, 8118, 8139, 8139,
                    8184, 8184, 8235, 8235, 8235, 8235, 8235, 8286, 8286, 8331, 8331,
                    8376, 8376, 8421, 8421, 8466, 8466, 8511, 8511, 8529, 8541, 8547,
                    8547, 8553, 8553, 8559, 8559, 8565, 8571, 8577, 8595, 8595, 8595,
                    8595, 8595, 8625, 8625, 8661, 8661, 8721, 8721, 8787, 8787, 8787,
                    8787, 8787, 8853, 8853, 8913, 8913, 8973, 8973, 9033, 9033, 9093,
                    9093, 9153, 9153, 9186, 9204, 9204, 9219, 9219, 9219, 9234, 9234,
                    9255, 9255, 9300, 9300, 9351, 9351, 9351, 9351, 9351, 9402, 9402,
                    9447, 9447, 9492, 9492, 9537, 9537, 9582, 9582, 9627, 9627, 9645,
                    9657, 9657, 9657, 9657, 9672, 9672, 9693, 9693, 9738, 9738, 9789,
                    9789, 9789, 9789, 9789, 9840, 9840, 9885, 9885, 9930, 9930, 9975,
                    9975, 10020, 10020, 10065, 10065, 10083, 10095, 10095, 10110, 10119,
                    10119, 10119, 10128, 10128, 10143, 10143, 10182, 10182, 10227, 10227,
                    10227, 10227, 10227, 10272, 10272, 10311, 10311, 10350, 10350, 10389,
                    10389, 10428, 10428, 10467, 10467, 10479, 10485, 10485, 10485, 10485,
                    10494, 10494, 10515, 10515, 10560, 10560, 10611, 10611, 10611, 10611,
                    10611, 10662, 10662, 10707, 10707, 10752, 10752, 10797, 10797, 10842,
                    10842, 10887, 10887, 10905, 10911, 10911, 10911, 10914, 10914, 10914,
                    10917, 10917, 10923, 10923, 10923, 10923, 10923, 10929, 10932, 10932,
                    10932, 10932, 10932, 10932, 10932, 10941, 10941, 10956, 10956, 10995,
                    10995, 11040, 11040, 11040, 11040, 11040, 11085, 11085, 11124, 11124,
                    11163, 11163, 11202, 11202, 11241, 11241, 11280, 11280, 11292, 11295,
                    11295, 11295, 11298, 11298, 11307, 11307, 11340, 11340, 11379, 11379,
                    11379, 11379, 11379, 11418, 11418, 11451, 11451, 11484, 11484, 11517,
                    11517, 11550, 11550, 11583, 11583, 11589, 11589, 11592, 11592, 11595,
                    11598, 11601, 11601, 11601, 11601, 11631, 11631, 11631, 11631, 11661,
                    11661, 11667, 11667, 11697, 11703, 11721, 11721, 11739, 11739, 11757,
                    11757, 11757, 11775, 11775, 11799, 11799, 11847, 11847, 11901, 11901,
                    11901, 11901, 11901, 11955, 11955, 12003, 12003, 12051, 12051, 12099,
                    12099, 12147, 12147, 12195, 12195, 12216, 12222, 12228, 12228, 12231,
                    12231, 12231, 12231, 12231, 12234, 12234, 12240, 12243, 12246, 12246,
                    12246, 12252, 12252, 12255, 12255, 12258, 12258, 12261, 12264, 12264,
                    12267, 12267, 12270, 12270, 12270, 12270, 12321, 12321, 12321, 12321,
                    12321, 12330, 12330, 12363, 12363, 12402, 12402, 12402, 12402, 12402,
                    12441, 12441, 12474, 12474, 12507, 12507, 12540, 12540, 12573, 12573,
                    12606, 12606, 12612, 12612, 12612, 12612, 12612, 12612, 12663, 12666,
                    12669, 12669, 12720, 12720, 12720, 12720, 12726, 12732, 12732, 12732,
                    12732, 12738, 12738, 12750, 12750, 12786, 12786, 12828, 12828, 12828,
                    12828, 12828, 12870, 12870, 12906, 12906, 12942, 12942, 12978, 12978,
                    13014, 13014, 13050, 13050, 13059, 13059, 13065, 13065, 13116, 13116,
                    13116, 13167, 13170, 13170, 13251, 13302, 13353, 13353, 13404, 13455,
                    13482, 13482, 13485, 13485, 13485, 13491, 13494, 13494, 13494, 13521,
                    13521, 13521, 13527, 13527, 13527, 13533, 13539, 13539, 13566, 13566,
                    13566, 13566, 13566, 13593, 13593, 13620, 13620, 13647, 13647, 13674,
                    13674, 13701, 13701, 13728, 13755, 13782, 13809, 13812,
                ];
                static SHIFT_TERM_FOLDS: &[u32] = &[
                    9, 16777313, 199, 16777396, 1923, 16777313, 4584, 16777345, 5067,
                    16777360, 5324, 16777345, 5327, 16777369, 5329, 16777369, 5355,
                    16777369,
                ];
                let mut shift_term_fold_cursor = 0usize;
                static SHIFT_NONTERM_FOLDS: &[u32] = &[
                    1, 16777311, 13, 16777315, 21, 16777398, 29, 33554615, 30, 16777401,
                    356, 16777330, 397, 16777317, 400, 16777330, 404, 16777315, 412,
                    16777330, 453, 16777317, 456, 16777332, 506, 33554549, 508, 33620068,
                    512, 16777319, 559, 16777321, 610, 16777323, 657, 16777325, 659,
                    16777338, 667, 16777340, 708, 33620091, 712, 16777327, 714, 16777343,
                    716, 16777332, 766, 33554549, 768, 33620068, 772, 16777319, 819,
                    16777321, 870, 16777323, 917, 16777325, 919, 16777338, 927, 16777340,
                    968, 33620091, 972, 16777348, 975, 16777350, 981, 33620103, 982,
                    16777352, 1029, 16777319, 1076, 33620105, 1077, 16777319, 1080,
                    16777354, 1083, 16777377, 1087, 16777356, 1135, 33554573, 1136,
                    33620107, 1138, 16777362, 1142, 33620115, 1145, 16777367, 1149,
                    16777382, 1156, 16777387, 1223, 16777392, 1272, 33620145, 1274,
                    33554599, 1278, 16777390, 1281, 16777371, 1285, 33620124, 1286,
                    16777375, 1288, 16777380, 1290, 16777377, 1292, 33620128, 1293,
                    33554528,
                ];
                let mut shift_nonterm_fold_cursor = 0usize;
                let num_rules = 190usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(RULE_NAMES[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: RULE_LENGTHS[i] as usize,
                        });
                }
                let num_states = 873usize;
                let mut state_rows = Vec::with_capacity(num_states);
                for i in 0..num_states {
                    let term_start = SHIFT_TERM_OFFSETS[i] as usize;
                    let term_end = SHIFT_TERM_OFFSETS[i + 1] as usize;
                    let mut shift_goto_map_term = Vec::with_capacity(
                        term_end - term_start,
                    );
                    for idx in term_start..term_end {
                        let val = SHIFT_TERM_DATA[idx];
                        let term_class = TerminalClasses::from_usize(
                            (val & 0x7fff) as usize,
                        );
                        let state = ((val >> 15) & 0xffff) as usize;
                        let push = (val >> 31) != 0;
                        let fold = if shift_term_fold_cursor < SHIFT_TERM_FOLDS.len()
                            && SHIFT_TERM_FOLDS[shift_term_fold_cursor] as usize == idx
                        {
                            let packed = SHIFT_TERM_FOLDS[shift_term_fold_cursor + 1];
                            shift_term_fold_cursor += 2;
                            ::rusty_lr::parser::table::FoldAction::from_packed(packed)
                        } else {
                            ::rusty_lr::parser::table::FoldAction::None
                        };
                        shift_goto_map_term
                            .push((
                                term_class,
                                ::rusty_lr::parser::table::IntermediateShift::with_fold(
                                    state,
                                    push,
                                    fold,
                                ),
                            ));
                    }
                    let nonterm_start = SHIFT_NONTERM_OFFSETS[i] as usize;
                    let nonterm_end = SHIFT_NONTERM_OFFSETS[i + 1] as usize;
                    let mut shift_goto_map_nonterm = Vec::with_capacity(
                        nonterm_end - nonterm_start,
                    );
                    for idx in nonterm_start..nonterm_end {
                        let val = SHIFT_NONTERM_DATA[idx];
                        let nonterm = NonTerminals::from_usize((val & 0x7fff) as usize);
                        let state = ((val >> 15) & 0xffff) as usize;
                        let push = (val >> 31) != 0;
                        let fold = if shift_nonterm_fold_cursor
                            < SHIFT_NONTERM_FOLDS.len()
                            && SHIFT_NONTERM_FOLDS[shift_nonterm_fold_cursor] as usize
                                == idx
                        {
                            let packed = SHIFT_NONTERM_FOLDS[shift_nonterm_fold_cursor
                                + 1];
                            shift_nonterm_fold_cursor += 2;
                            ::rusty_lr::parser::table::FoldAction::from_packed(packed)
                        } else {
                            ::rusty_lr::parser::table::FoldAction::None
                        };
                        shift_goto_map_nonterm
                            .push((
                                nonterm,
                                ::rusty_lr::parser::table::IntermediateShift::with_fold(
                                    state,
                                    push,
                                    fold,
                                ),
                            ));
                    }
                    let reduce_start = REDUCE_OFFSETS[i] as usize;
                    let reduce_end = REDUCE_OFFSETS[i + 1] as usize;
                    let mut reduce_map = Vec::new();
                    let mut shift_first_terms = Vec::new();
                    let mut idx = reduce_start;
                    while idx < reduce_end {
                        let term_val = REDUCE_DATA[idx];
                        let term_class = TerminalClasses::from_usize(
                            (term_val & 0x7fff) as usize,
                        );
                        if (term_val >> 31) != 0 {
                            shift_first_terms.push(term_class);
                        }
                        let len = REDUCE_DATA[idx + 1] as usize;
                        let mut rules = Vec::with_capacity(len);
                        for r_idx in 0..len {
                            rules.push(REDUCE_DATA[idx + 2 + r_idx] as usize);
                        }
                        reduce_map.push((term_class, rules));
                        idx += 2 + len;
                    }
                    let intermediate = ::rusty_lr::parser::state::IntermediateState {
                        shift_goto_map_term,
                        shift_goto_map_nonterm,
                        reduce_map,
                        shift_first_terms,
                        chain: None,
                        ruleset: Vec::new(),
                    };
                    state_rows.push(intermediate);
                }
                debug_assert_eq!(shift_term_fold_cursor, SHIFT_TERM_FOLDS.len());
                debug_assert_eq!(shift_nonterm_fold_cursor, SHIFT_NONTERM_FOLDS.len());
                static CHAIN_STATE_META: &[u16] = &[
                    285, 286, 3, 601, 602, 2, 615, 616, 2, 673, 674, 2, 677, 678, 2, 687,
                    688, 3, 726, 727, 5, 730, 731, 2, 734, 735, 2, 780, 781, 2, 836, 837,
                    2, 845, 846, 2,
                ];
                static CHAIN_STEPS: &[u16] = &[
                    59, 18, 32823, 20, 32823, 32823, 23, 2, 32823, 32823, 58, 65, 32824,
                    63, 27, 32823, 9, 32823, 58, 32823, 58, 32823, 66, 32823, 36, 32823,
                    60, 32823, 60,
                ];
                let mut chain_step_cursor = 0usize;
                for meta in CHAIN_STATE_META.chunks_exact(3) {
                    let state_idx = meta[0] as usize;
                    let target = meta[1] as usize;
                    let len = meta[2] as usize;
                    let mut steps = Vec::with_capacity(len);
                    for &raw in &CHAIN_STEPS[chain_step_cursor..chain_step_cursor + len]
                    {
                        let term_class = TerminalClasses::from_usize(
                            (raw & 0x7fff) as usize,
                        );
                        let push = (raw >> 15) != 0;
                        steps.push((term_class, push));
                    }
                    chain_step_cursor += len;
                    state_rows[state_idx].chain = Some(::rusty_lr::parser::state::IntermediateChain {
                        steps,
                        target,
                    });
                }
                ::rusty_lr::parser::table::IntermediateTables {
                    state_rows,
                    rules,
                }
                    .into()
            })
    }
    #[doc(hidden)]
    fn __rusty_lr_parser_version() -> (usize, usize, usize) {
        (4, 9, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (1, 40, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (4, 9, 0)
    }
}

// ==============================Generated Codes End===============================
        