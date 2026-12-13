//! AST definitions for parsed Haskell modules, declarations, and expressions.

use crate::lexer::Span;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Module {
    pub pragmas: Vec<(String, Span)>,
    pub name: Option<String>,
    pub exports: Option<Vec<String>>,
    pub imports: Vec<ImportDecl>,
    pub decls: Vec<Decl>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ImportDecl {
    pub qualified: bool,
    pub module_name: String,
    pub alias: Option<String>,
    pub hiding: bool,
    pub import_list: Option<Vec<String>>,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Decl {
    TypeSig {
        names: Vec<String>,
        type_tokens: Vec<String>,
        span: Span,
    },
    FunBind {
        name: String,
        body_span: Span,
        expr: Expr,
        /// Additional expressions from guarded clauses (`| ... = ...`) and `where` bindings.
        extra_exprs: Vec<Expr>,
        span: Span,
    },
    DataDecl {
        name: String,
        is_newtype: bool,
        span: Span,
    },
    TypeAlias {
        name: String,
        span: Span,
    },
    ClassDecl {
        name: String,
        span: Span,
    },
    InstanceDecl {
        header: String,
        span: Span,
    },
    Other {
        raw_head: String,
        span: Span,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Expr {
    Var(String, Span),
    Con(String, Span),
    Lit(String, Span),
    App(Box<Expr>, Box<Expr>, Span),
    Infix {
        op: String,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
        span: Span,
    },
    Lambda {
        params: Vec<String>,
        body: Box<Expr>,
        span: Span,
    },
    If {
        cond: Box<Expr>,
        then_branch: Box<Expr>,
        else_branch: Box<Expr>,
        span: Span,
    },
    Paren(Box<Expr>, Span),
    Tuple(Vec<Expr>, Span),
    List(Vec<Expr>, Span),
    Do(Vec<DoStmt>, Span),
    Case {
        scrutinee: Box<Expr>,
        alts: Vec<CaseAlt>,
        span: Span,
    },
    Let {
        bindings_span: Span,
        body: Box<Expr>,
        span: Span,
    },
    Unknown(String, Span),
    /// Source whose structure is not (fully) understood, e.g. type annotations, record updates,
    /// or operators of unknown fixity. Holds the sub-expressions that were parsed completely.
    Opaque(Vec<Expr>, Span),
}

impl Expr {
    pub fn span(&self) -> Span {
        match self {
            Expr::Var(_, s)
            | Expr::Con(_, s)
            | Expr::Lit(_, s)
            | Expr::App(_, _, s)
            | Expr::Infix { span: s, .. }
            | Expr::Lambda { span: s, .. }
            | Expr::If { span: s, .. }
            | Expr::Paren(_, s)
            | Expr::Tuple(_, s)
            | Expr::List(_, s)
            | Expr::Do(_, s)
            | Expr::Case { span: s, .. }
            | Expr::Let { span: s, .. }
            | Expr::Unknown(_, s)
            | Expr::Opaque(_, s) => *s,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DoStmt {
    Bind { pat: String, expr: Expr, span: Span },
    Expr { expr: Expr, span: Span },
    Let { raw: String, span: Span },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CaseAlt {
    pub pattern: String,
    pub expr: Expr,
    pub span: Span,
}
