//! Layout-driven recursive-descent + precedence-aware Haskell parser.
//! Handles guarded bindings, `where` clauses, nested tuples, and falls back gracefully on exotic GHC extensions.

use crate::ast::{CaseAlt, Decl, DoStmt, Expr, ImportDecl, Module};
use crate::layout::{resolve_layout, LayoutToken, LayoutTokenKind};
use crate::lexer::{Span, Token, TokenKind};

pub fn parse_module(tokens: &[Token]) -> Module {
    let pragmas = tokens
        .iter()
        .filter(|t| t.kind == TokenKind::Pragma)
        .map(|t| (t.text.clone(), t.span))
        .collect();

    let ltokens = resolve_layout(tokens);
    let mut p = Parser {
        tokens: &ltokens,
        pos: 0,
    };

    let (name, exports) = p.parse_module_header();
    p.consume_open_brace();

    let mut imports = Vec::new();
    let mut decls = Vec::new();

    while !p.is_eof() && !p.at_close_brace() {
        p.skip_semis();
        if p.is_eof() || p.at_close_brace() {
            break;
        }
        if p.at_keyword("import") {
            if let Some(imp) = p.parse_import() {
                imports.push(imp);
            }
        } else {
            let decl = p.parse_decl();
            decls.push(decl);
        }
        p.skip_semis();
    }

    Module {
        pragmas,
        name,
        exports,
        imports,
        decls,
    }
}

struct Parser<'a> {
    tokens: &'a [LayoutToken],
    pos: usize,
}

impl<'a> Parser<'a> {
    fn is_eof(&self) -> bool {
        self.pos >= self.tokens.len()
    }

    fn peek(&self) -> Option<&LayoutToken> {
        self.tokens.get(self.pos)
    }

    fn advance(&mut self) -> Option<&LayoutToken> {
        let tok = self.tokens.get(self.pos);
        if tok.is_some() {
            self.pos += 1;
        }
        tok
    }

    fn at_keyword(&self, kw: &str) -> bool {
        self.peek()
            .map(|t| matches!(t.kind, LayoutTokenKind::Real(TokenKind::Keyword)) && t.text == kw)
            .unwrap_or(false)
    }

    fn at_delim(&self, d: &str) -> bool {
        self.peek()
            .map(|t| matches!(t.kind, LayoutTokenKind::Real(TokenKind::Delimiter)) && t.text == d)
            .unwrap_or(false)
    }

    fn at_open_brace(&self) -> bool {
        self.peek()
            .map(|t| {
                matches!(t.kind, LayoutTokenKind::VirtualOpenBrace)
                    || (matches!(t.kind, LayoutTokenKind::Real(TokenKind::Delimiter)) && t.text == "{")
            })
            .unwrap_or(false)
    }

    fn at_close_brace(&self) -> bool {
        self.peek()
            .map(|t| {
                matches!(t.kind, LayoutTokenKind::VirtualCloseBrace)
                    || (matches!(t.kind, LayoutTokenKind::Real(TokenKind::Delimiter)) && t.text == "}")
            })
            .unwrap_or(false)
    }

    fn at_semi(&self) -> bool {
        self.peek()
            .map(|t| {
                matches!(t.kind, LayoutTokenKind::VirtualSemicolon)
                    || (matches!(t.kind, LayoutTokenKind::Real(TokenKind::Delimiter)) && t.text == ";")
            })
            .unwrap_or(false)
    }

    fn consume_open_brace(&mut self) {
        if self.at_open_brace() {
            self.advance();
        }
    }

    fn skip_semis(&mut self) {
        while self.at_semi() {
            self.advance();
        }
    }

    fn parse_module_header(&mut self) -> (Option<String>, Option<Vec<String>>) {
        if !self.at_keyword("module") {
            return (None, None);
        }
        self.advance();
        let name = self.advance().map(|t| t.text.clone());

        let mut exports = None;
        if self.at_delim("(") {
            self.advance();
            let mut items = Vec::new();
            let mut depth = 1usize;
            while !self.is_eof() && depth > 0 {
                if self.at_delim("(") {
                    depth += 1;
                    self.advance();
                } else if self.at_delim(")") {
                    depth -= 1;
                    self.advance();
                } else if let Some(t) = self.advance() {
                    if t.text != "," {
                        items.push(t.text.clone());
                    }
                }
            }
            exports = Some(items);
        }

        if self.at_keyword("where") {
            self.advance();
        }
        (name, exports)
    }

    fn parse_import(&mut self) -> Option<ImportDecl> {
        let start_span = self.peek()?.span;
        self.advance(); // `import`

        let mut qualified = false;
        if self.at_keyword("qualified") {
            qualified = true;
            self.advance();
        }
        // PackageImports: `import "base" Data.List`
        if matches!(
            self.peek().map(|t| &t.kind),
            Some(LayoutTokenKind::Real(TokenKind::StringLit))
        ) {
            self.advance();
        }

        let module_name = self.advance()?.text.clone();
        if self.at_keyword("qualified") {
            qualified = true;
            self.advance();
        }

        let mut alias = None;
        if self.peek().map(|t| t.text == "as").unwrap_or(false) {
            self.advance();
            alias = self.advance().map(|t| t.text.clone());
        }

        let mut hiding = false;
        if self.peek().map(|t| t.text == "hiding").unwrap_or(false) {
            hiding = true;
            self.advance();
        }

        let mut import_list = None;
        let mut end_span = start_span;
        if self.at_delim("(") {
            self.advance();
            let mut list = Vec::new();
            let mut depth = 1usize;
            while !self.is_eof() && depth > 0 {
                if self.at_delim("(") {
                    depth += 1;
                    self.advance();
                } else if self.at_delim(")") {
                    depth -= 1;
                    if let Some(t) = self.advance() {
                        end_span = t.span;
                    }
                } else if let Some(t) = self.advance() {
                    if t.text != "," {
                        list.push(t.text.clone());
                    }
                    end_span = t.span;
                }
            }
            import_list = Some(list);
        }

        while !self.is_eof() && !self.at_semi() && !self.at_close_brace() {
            if let Some(t) = self.advance() {
                end_span = t.span;
            }
        }

        Some(ImportDecl {
            qualified,
            module_name,
            alias,
            hiding,
            import_list,
            span: Span {
                start: start_span.start,
                end: end_span.end.max(start_span.end),
                line: start_span.line,
                col: start_span.col,
            },
        })
    }

    fn collect_decl_tokens(&mut self) -> Vec<LayoutToken> {
        let mut decl_toks = Vec::new();
        let mut brace_depth = 0usize;
        while !self.is_eof() {
            if brace_depth == 0 && (self.at_semi() || self.at_close_brace()) {
                break;
            }
            if self.at_open_brace() {
                brace_depth += 1;
            } else if self.at_close_brace() {
                brace_depth = brace_depth.saturating_sub(1);
            }
            if let Some(t) = self.advance() {
                decl_toks.push(t.clone());
            }
        }
        decl_toks
    }

    fn parse_decl(&mut self) -> Decl {
        let decl_toks = self.collect_decl_tokens();
        parse_decl_tokens(&decl_toks)
    }
}

fn parse_decl_tokens(decl_toks: &[LayoutToken]) -> Decl {
    if decl_toks.is_empty() {
        return Decl::Other {
            raw_head: String::new(),
            span: Span {
                start: 0,
                end: 0,
                line: 1,
                col: 1,
            },
        };
    }

    let first = &decl_toks[0];
    // Virtual tokens carry the span of the *following* token, so end at the last real one.
    let last = decl_toks.iter().rev().find(|t| !t.is_virtual()).unwrap_or(first);
    let full_span = Span {
        start: first.span.start,
        end: last.span.end,
        line: first.span.line,
        col: first.span.col,
    };

    if matches!(first.kind, LayoutTokenKind::Real(TokenKind::Keyword)) {
        match first.text.as_str() {
            "data" | "newtype" => {
                let is_newtype = first.text == "newtype";
                let name = decl_toks.get(1).map(|t| t.text.clone()).unwrap_or_default();
                return Decl::DataDecl {
                    name,
                    is_newtype,
                    span: full_span,
                };
            }
            "type" => {
                let name = decl_toks.get(1).map(|t| t.text.clone()).unwrap_or_default();
                return Decl::TypeAlias {
                    name,
                    span: full_span,
                };
            }
            "class" => {
                let name = decl_toks
                    .iter()
                    .skip(1)
                    .find(|t| matches!(t.kind, LayoutTokenKind::Real(TokenKind::ConIdent)))
                    .map(|t| t.text.clone())
                    .unwrap_or_default();
                return Decl::ClassDecl {
                    name,
                    span: full_span,
                };
            }
            "instance" => {
                let header = decl_toks
                    .iter()
                    .skip(1)
                    .take_while(|t| t.text != "where")
                    .map(|t| t.text.as_str())
                    .collect::<Vec<_>>()
                    .join(" ");
                return Decl::InstanceDecl {
                    header,
                    span: full_span,
                };
            }
            _ => {}
        }
    }

    // Type signature (`foo, bar :: ...` or `(|>) :: ...`)
    if let Some(colon_idx) = find_top_level_symbol(decl_toks, "::") {
        let lhs = &decl_toks[..colon_idx];
        if lhs.iter().all(|t| {
            matches!(
                t.kind,
                LayoutTokenKind::Real(TokenKind::Ident)
                    | LayoutTokenKind::Real(TokenKind::Symbol)
                    | LayoutTokenKind::Real(TokenKind::Delimiter)
            )
        }) {
            let mut names = Vec::new();
            let mut k = 0usize;
            while k < lhs.len() {
                if matches!(lhs[k].kind, LayoutTokenKind::Real(TokenKind::Ident)) {
                    names.push(lhs[k].text.clone());
                    k += 1;
                } else if lhs[k].text == "("
                    && matches!(
                        lhs.get(k + 1).map(|t| &t.kind),
                        Some(LayoutTokenKind::Real(TokenKind::Symbol))
                    )
                    && lhs.get(k + 2).map(|t| t.text.as_str()) == Some(")")
                {
                    names.push(lhs[k + 1].text.clone());
                    k += 3;
                } else {
                    k += 1;
                }
            }
            let type_tokens = decl_toks[colon_idx + 1..]
                .iter()
                .filter(|t| !t.is_virtual())
                .map(|t| t.text.clone())
                .collect();
            if !names.is_empty() {
                return Decl::TypeSig {
                    names,
                    type_tokens,
                    span: full_span,
                };
            }
        }
    }

    // Function/value/operator/pattern binding (`foo args = ...`, `(|>) x f = ...`, `(a, b) = ...`)
    if (!matches!(first.kind, LayoutTokenKind::Real(TokenKind::Keyword))
        || matches!(first.text.as_str(), "qualified" | "forall"))
        && (find_top_level_symbol(decl_toks, "=").is_some()
            || find_top_level_symbol(decl_toks, "|").is_some())
    {
        let name = if matches!(first.kind, LayoutTokenKind::Real(TokenKind::Ident))
            || matches!(first.text.as_str(), "qualified" | "forall")
        {
            first.text.clone()
        } else if first.text == "("
            && matches!(
                decl_toks.get(1).map(|t| &t.kind),
                Some(LayoutTokenKind::Real(TokenKind::Symbol))
            )
            && decl_toks.get(2).map(|t| t.text.as_str()) == Some(")")
        {
            decl_toks[1].text.clone()
        } else {
            String::new()
        };
        let (main_part, where_part) = split_top_level_where(decl_toks);
        let mut exprs = extract_guarded_and_rhs_exprs(main_part);

        // Parse local bindings inside `where { ... }` and collect their expressions
        if !where_part.is_empty() {
            let mut wp = Parser {
                tokens: where_part,
                pos: 0,
            };
            wp.consume_open_brace();
            while !wp.is_eof() && !wp.at_close_brace() {
                wp.skip_semis();
                if wp.is_eof() || wp.at_close_brace() {
                    break;
                }
                let local_decl = wp.parse_decl();
                if let Decl::FunBind {
                    expr,
                    mut extra_exprs,
                    ..
                } = local_decl
                {
                    exprs.push(expr);
                    exprs.append(&mut extra_exprs);
                }
                wp.skip_semis();
            }
        }

        let primary = if !exprs.is_empty() {
            exprs.remove(0)
        } else {
            Expr::Unknown(String::new(), full_span)
        };
        let body_span = primary.span();
        return Decl::FunBind {
            name,
            body_span,
            expr: primary,
            extra_exprs: exprs,
            span: full_span,
        };
    }

    Decl::Other {
        raw_head: first.text.clone(),
        span: full_span,
    }
}

fn split_top_level_where(toks: &[LayoutToken]) -> (&[LayoutToken], &[LayoutToken]) {
    let mut depth = 0usize;
    for (idx, t) in toks.iter().enumerate() {
        if t.is_virtual() {
            if matches!(t.kind, LayoutTokenKind::VirtualOpenBrace) {
                depth += 1;
            } else if matches!(t.kind, LayoutTokenKind::VirtualCloseBrace) {
                depth = depth.saturating_sub(1);
            }
            continue;
        }
        if matches!(t.kind, LayoutTokenKind::Real(TokenKind::Delimiter)) {
            match t.text.as_str() {
                "(" | "[" | "{" | "(#" => depth += 1,
                ")" | "]" | "}" | "#)" => depth = depth.saturating_sub(1),
                _ => {}
            }
        }
        if depth == 0
            && matches!(t.kind, LayoutTokenKind::Real(TokenKind::Keyword))
            && t.text == "where"
        {
            return (&toks[..idx], &toks[idx + 1..]);
        }
    }
    (toks, &[])
}

fn extract_guarded_and_rhs_exprs(toks: &[LayoutToken]) -> Vec<Expr> {
    let mut out = Vec::new();
    let mut eq_positions = Vec::new();
    let mut pipe_positions = Vec::new();
    let mut depth = 0usize;

    for (idx, t) in toks.iter().enumerate() {
        if t.is_virtual() {
            if matches!(t.kind, LayoutTokenKind::VirtualOpenBrace) {
                depth += 1;
            } else if matches!(t.kind, LayoutTokenKind::VirtualCloseBrace) {
                depth = depth.saturating_sub(1);
            }
            continue;
        }
        if matches!(t.kind, LayoutTokenKind::Real(TokenKind::Delimiter)) {
            match t.text.as_str() {
                "(" | "[" | "{" | "(#" => depth += 1,
                ")" | "]" | "}" | "#)" => depth = depth.saturating_sub(1),
                _ => {}
            }
        }
        if depth == 0 && matches!(t.kind, LayoutTokenKind::Real(TokenKind::Symbol)) {
            if t.text == "=" {
                eq_positions.push(idx);
            } else if t.text == "|" {
                pipe_positions.push(idx);
            }
        }
    }

    if eq_positions.is_empty() {
        return out;
    }

    if pipe_positions.is_empty() {
        // Simple unguarded binding: `f args = rhs`
        let rhs = &toks[eq_positions[0] + 1..];
        out.push(parse_rhs_slice(rhs));
        return out;
    }

    // Guarded binding: parse each guard condition (`| cond =`) and each RHS (`= body`)
    for &p_idx in &pipe_positions {
        if let Some(&next_eq) = eq_positions.iter().find(|&&e| e > p_idx) {
            let guard_slice = &toks[p_idx + 1..next_eq];
            if !guard_slice.is_empty() {
                out.push(parse_expr_slice(guard_slice));
            }
        }
    }
    for (i, &e_idx) in eq_positions.iter().enumerate() {
        let end = pipe_positions
            .iter()
            .copied()
            .find(|&p| p > e_idx)
            .unwrap_or(toks.len());
        let rhs_slice = &toks[e_idx + 1..end];
        if !rhs_slice.is_empty() || i == 0 {
            out.push(parse_rhs_slice(rhs_slice));
        }
    }

    out
}

fn find_top_level_symbol(toks: &[LayoutToken], sym: &str) -> Option<usize> {
    let mut depth = 0usize;
    for (idx, t) in toks.iter().enumerate() {
        if t.is_virtual() {
            if matches!(t.kind, LayoutTokenKind::VirtualOpenBrace) {
                depth += 1;
            } else if matches!(t.kind, LayoutTokenKind::VirtualCloseBrace) {
                depth = depth.saturating_sub(1);
            }
            continue;
        }
        if matches!(t.kind, LayoutTokenKind::Real(TokenKind::Delimiter)) {
            match t.text.as_str() {
                "(" | "[" | "{" | "(#" => depth += 1,
                ")" | "]" | "}" | "#)" => depth = depth.saturating_sub(1),
                _ => {}
            }
        }
        if depth == 0 && matches!(t.kind, LayoutTokenKind::Real(TokenKind::Symbol)) && t.text == sym
        {
            return Some(idx);
        }
    }
    None
}

pub fn parse_expr_slice(tokens: &[LayoutToken]) -> Expr {
    let mut ep = ExprParser { tokens, pos: 0 };
    ep.parse_expr()
}

/// Parse a complete right-hand side. If real tokens remain after the expression, its extent
/// is not trustworthy, so the whole slice becomes `Opaque`.
fn parse_rhs_slice(tokens: &[LayoutToken]) -> Expr {
    let mut ep = ExprParser { tokens, pos: 0 };
    let expr = ep.parse_expr();
    if tokens[ep.pos..].iter().all(|t| t.is_virtual()) {
        return expr;
    }
    ep.pos = tokens.len();
    Expr::Opaque(Vec::new(), ep.span_from(0))
}

/// Invariant: every returned expression's span covers exactly the source it stands for.
/// Syntax that is not understood becomes `Expr::Opaque` instead of being dropped, because
/// auto-fixes copy and replace source text by span.
struct ExprParser<'a> {
    tokens: &'a [LayoutToken],
    pos: usize,
}

impl<'a> ExprParser<'a> {
    fn peek(&self) -> Option<&'a LayoutToken> {
        self.tokens.get(self.pos)
    }

    fn is_eof(&self) -> bool {
        self.pos >= self.tokens.len()
    }

    fn at_kw(&self, kw: &str) -> bool {
        self.peek().map(|t| is_real(t, TokenKind::Keyword, kw)).unwrap_or(false)
    }

    fn at_sym(&self, sym: &str) -> bool {
        self.peek().map(|t| is_real(t, TokenKind::Symbol, sym)).unwrap_or(false)
    }

    fn at_delim(&self, d: &str) -> bool {
        self.peek().map(|t| is_real(t, TokenKind::Delimiter, d)).unwrap_or(false)
    }

    fn at_arrow(&self) -> bool {
        self.at_sym("->") || self.at_sym("→")
    }

    fn at_virtual(&self, kind: LayoutTokenKind) -> bool {
        self.peek().map(|t| t.kind == kind).unwrap_or(false)
    }

    fn at_block_open(&self) -> bool {
        self.at_virtual(LayoutTokenKind::VirtualOpenBrace) || self.at_delim("{")
    }

    fn at_block_close(&self) -> bool {
        self.at_virtual(LayoutTokenKind::VirtualCloseBrace) || self.at_delim("}")
    }

    fn at_semi(&self) -> bool {
        self.at_virtual(LayoutTokenKind::VirtualSemicolon) || self.at_delim(";")
    }

    /// Tokens that end an implicit block through Haskell's `parse-error(t)` rule.
    fn at_implicit_block_end(&self) -> bool {
        [")", "]", ",", "#)"].iter().any(|d| self.at_delim(d))
            || ["then", "else", "of", "in"].iter().any(|k| self.at_kw(k))
    }

    /// Span of the real tokens in `start_pos..self.pos`. Virtual tokens are ignored since they
    /// carry the span of the token that follows them.
    fn span_from(&self, start_pos: usize) -> Span {
        let mut real = self.tokens[start_pos..self.pos].iter().filter(|t| !t.is_virtual());
        if let Some(first) = real.next() {
            let last = real.last().unwrap_or(first);
            return Span { end: last.span.end, ..first.span };
        }
        let at = self
            .peek()
            .or_else(|| self.tokens.last())
            .map(|t| t.span)
            .unwrap_or(Span { start: 0, end: 0, line: 1, col: 1 });
        Span { end: at.start, ..at }
    }

    fn at_expr_end(&self) -> bool {
        let Some(t) = self.peek() else { return true };
        match &t.kind {
            LayoutTokenKind::VirtualOpenBrace => false,
            LayoutTokenKind::VirtualSemicolon | LayoutTokenKind::VirtualCloseBrace => true,
            LayoutTokenKind::Real(TokenKind::Delimiter) => {
                matches!(t.text.as_str(), ")" | "]" | "}" | "," | ";" | "#)")
            }
            LayoutTokenKind::Real(TokenKind::Keyword) => {
                matches!(t.text.as_str(), "then" | "else" | "of" | "in" | "where")
            }
            LayoutTokenKind::Real(TokenKind::Symbol) => {
                matches!(t.text.as_str(), "->" | "→" | "=" | "|" | "<-" | "←")
            }
            _ => false,
        }
    }

    /// Advance over one token, or over a whole bracketed group if one starts here.
    fn skip_group(&mut self) {
        let mut depth = 0usize;
        while let Some(t) = self.peek() {
            self.pos += 1;
            match &t.kind {
                LayoutTokenKind::VirtualOpenBrace => depth += 1,
                LayoutTokenKind::VirtualCloseBrace => depth = depth.saturating_sub(1),
                LayoutTokenKind::Real(TokenKind::Delimiter) => match t.text.as_str() {
                    "(" | "[" | "{" | "(#" => depth += 1,
                    ")" | "]" | "}" | "#)" => depth = depth.saturating_sub(1),
                    _ => {}
                },
                _ => {}
            }
            if depth == 0 {
                break;
            }
        }
    }

    fn skip_to_expr_end(&mut self) {
        while !self.at_expr_end() {
            self.skip_group();
        }
    }

    /// Skip everything up to the delimiter closing the current bracket.
    fn skip_to_delim(&mut self, close: &str) {
        while !self.is_eof() && !self.at_delim(close) {
            self.skip_group();
        }
    }

    fn parse_expr(&mut self) -> Expr {
        let start = self.pos;
        let expr = self.parse_operators();
        if self.at_sym("::") || self.at_sym("∷") {
            while !self.at_expr_end() || self.at_arrow() {
                self.skip_group();
            }
            return Expr::Opaque(vec![expr], self.span_from(start));
        }
        if !self.at_expr_end() {
            // `expr` may be truncated, so it must not be linted on its own.
            self.skip_to_expr_end();
            return Expr::Opaque(Vec::new(), self.span_from(start));
        }
        expr
    }

    /// Fixities of well-known operators. Anything else may be declared with any fixity.
    fn op_precedence(op: &str) -> Option<(u8, bool)> {
        match op {
            "$" | "$!" | "`seq`" => Some((0, true)),
            ">>" | ">>=" | "&" | "<&>" => Some((1, false)),
            "=<<" | ">=>" | "<=<" => Some((1, true)),
            "||" => Some((2, true)),
            "&&" => Some((3, true)),
            "<|>" => Some((3, false)),
            "==" | "/=" | "<" | "<=" | ">" | ">=" | "<$>" | "<$" | "$>" | "<*>" | "*>" | "<*"
            | "`elem`" | "`notElem`" => Some((4, false)),
            "++" | ":" => Some((5, true)),
            "<>" => Some((6, true)),
            "+" | "-" => Some((6, false)),
            "*" | "/" | "`div`" | "`mod`" | "`quot`" | "`rem`" => Some((7, false)),
            "^" | "^^" | "**" => Some((8, true)),
            "." => Some((9, true)),
            "!!" => Some((9, false)),
            _ => None,
        }
    }

    /// The infix operator at the cursor and the number of tokens it occupies.
    fn peek_operator(&self) -> Option<(String, usize)> {
        let t = self.peek()?;
        if self.at_delim("`") {
            let name = self.tokens.get(self.pos + 1)?;
            let close = self.tokens.get(self.pos + 2)?;
            return is_real(close, TokenKind::Delimiter, "`")
                .then(|| (format!("`{}`", name.text), 3));
        }
        let is_op = matches!(t.kind, LayoutTokenKind::Real(TokenKind::Symbol))
            && !matches!(
                t.text.as_str(),
                "->" | "→" | "=" | "|" | "::" | "∷" | "<-" | "←" | "=>" | "⇒" | "\\"
            );
        is_op.then(|| (t.text.clone(), 1))
    }

    fn parse_operators(&mut self) -> Expr {
        let start = self.pos;
        if let Some((op, width)) = self.peek_operator() {
            if op != "-" {
                // `(+)` or a right section such as `(+ 1)`
                self.pos += width;
                if self.at_expr_end() {
                    return Expr::Unknown(op, self.span_from(start));
                }
                let rest = self.parse_operators();
                return Expr::Opaque(vec![rest], self.span_from(start));
            }
        }

        let mut operands = vec![self.parse_operand()];
        let mut ops: Vec<String> = Vec::new();
        while let Some((op, width)) = self.peek_operator() {
            self.pos += width;
            if self.at_expr_end() {
                // Left section such as `(x +)`
                return Expr::Opaque(operands, self.span_from(start));
            }
            ops.push(op);
            operands.push(self.parse_operand());
        }

        // With an unknown fixity in a longer chain the grouping cannot be determined.
        if ops.len() > 1 && ops.iter().any(|op| Self::op_precedence(op).is_none()) {
            return Expr::Opaque(operands, self.span_from(start));
        }
        let mut operands = operands.into_iter();
        let first = operands.next().expect("at least one operand");
        Self::build_infix(first, &mut operands, &ops, &mut 0, 0)
    }

    fn build_infix(
        mut lhs: Expr,
        operands: &mut std::vec::IntoIter<Expr>,
        ops: &[String],
        idx: &mut usize,
        min_prec: u8,
    ) -> Expr {
        while *idx < ops.len() {
            let op = &ops[*idx];
            let (prec, right_assoc) = Self::op_precedence(op).unwrap_or((9, false));
            if prec < min_prec {
                break;
            }
            let Some(next) = operands.next() else { break };
            *idx += 1;
            let next_min = if right_assoc { prec } else { prec + 1 };
            let rhs = Self::build_infix(next, operands, ops, idx, next_min);
            let span = Span { end: rhs.span().end, ..lhs.span() };
            lhs = Expr::Infix {
                op: op.clone(),
                lhs: Box::new(lhs),
                rhs: Box::new(rhs),
                span,
            };
        }
        lhs
    }

    fn parse_operand(&mut self) -> Expr {
        let start = self.pos;
        if let Some((op, width)) = self.peek_operator() {
            // Prefix occurrence: negation, a bang, or a Template Haskell splice
            self.pos += width;
            if self.at_expr_end() {
                return Expr::Unknown(op, self.span_from(start));
            }
            let inner = self.parse_app();
            return Expr::Opaque(vec![inner], self.span_from(start));
        }
        self.parse_app()
    }

    fn starts_atom(&self) -> bool {
        let Some(tok) = self.peek() else { return false };
        match &tok.kind {
            LayoutTokenKind::Real(kind) => match kind {
                TokenKind::Ident
                | TokenKind::ConIdent
                | TokenKind::Number
                | TokenKind::StringLit
                | TokenKind::CharLit
                | TokenKind::QuasiQuote
                | TokenKind::ThQuote
                | TokenKind::Label => true,
                TokenKind::Delimiter => matches!(tok.text.as_str(), "(" | "[" | "(#"),
                TokenKind::Keyword => matches!(tok.text.as_str(), "if" | "do" | "case" | "let"),
                TokenKind::Symbol => tok.text == "\\",
                _ => false,
            },
            _ => false,
        }
    }

    fn parse_app(&mut self) -> Expr {
        let mut expr = self.parse_record_atom();
        while self.starts_atom() {
            let arg = self.parse_record_atom();
            let span = Span { end: arg.span().end, ..expr.span() };
            expr = Expr::App(Box::new(expr), Box::new(arg), span);
        }
        expr
    }

    /// An atom with any record construction/update braces, which bind tighter than application.
    fn parse_record_atom(&mut self) -> Expr {
        let start = self.pos;
        let mut atom = self.parse_atom();
        while self.pos > start && self.at_delim("{") {
            self.skip_group();
            atom = Expr::Opaque(vec![atom], self.span_from(start));
        }
        atom
    }

    fn parse_atom(&mut self) -> Expr {
        let start = self.pos;
        if self.at_expr_end() {
            return Expr::Unknown(String::new(), self.span_from(start));
        }
        if self.at_kw("if") {
            return self.parse_if();
        }
        if self.at_sym("\\") {
            return self.parse_lambda();
        }
        if self.at_kw("do") {
            return self.parse_do();
        }
        if self.at_kw("case") {
            return self.parse_case();
        }
        if self.at_kw("let") {
            return self.parse_let();
        }
        if self.at_delim("(") {
            return self.parse_paren();
        }
        if self.at_delim("[") {
            return self.parse_list();
        }
        if self.at_delim("(#") || self.at_block_open() {
            self.skip_group();
            return Expr::Opaque(Vec::new(), self.span_from(start));
        }

        let tok = self.tokens[start].clone();
        self.pos += 1;
        match tok.kind {
            LayoutTokenKind::Real(TokenKind::Ident) => Expr::Var(tok.text, tok.span),
            LayoutTokenKind::Real(TokenKind::ConIdent) => Expr::Con(tok.text, tok.span),
            LayoutTokenKind::Real(TokenKind::Number)
            | LayoutTokenKind::Real(TokenKind::StringLit)
            | LayoutTokenKind::Real(TokenKind::CharLit) => Expr::Lit(tok.text, tok.span),
            _ => Expr::Unknown(tok.text, tok.span),
        }
    }

    fn parse_paren(&mut self) -> Expr {
        let start = self.pos;
        self.pos += 1;
        if self.at_delim(")") {
            self.pos += 1;
            return Expr::Con("()".to_string(), self.span_from(start));
        }
        let mut elems = vec![self.parse_expr()];
        let mut is_tuple = false;
        while self.at_delim(",") {
            is_tuple = true;
            self.pos += 1;
            if !self.at_delim(",") && !self.at_delim(")") {
                elems.push(self.parse_expr());
            }
        }
        // Virtual closers may sit before `)`; only real leftovers make the content opaque.
        let rest = self.pos;
        self.skip_to_delim(")");
        let complete = self.tokens[rest..self.pos].iter().all(|t| t.is_virtual());
        let closed = self.at_delim(")");
        if closed {
            self.pos += 1;
        }
        let span = self.span_from(start);
        if !complete || !closed {
            Expr::Opaque(Vec::new(), span)
        } else if is_tuple {
            Expr::Tuple(elems, span)
        } else {
            Expr::Paren(Box::new(elems.remove(0)), span)
        }
    }

    fn parse_list(&mut self) -> Expr {
        let start = self.pos;
        self.pos += 1;
        let mut elems = Vec::new();
        while !self.is_eof() && !self.at_delim("]") {
            elems.push(self.parse_expr());
            if !self.at_delim(",") {
                break;
            }
            self.pos += 1;
        }
        let complete = self.at_delim("]");
        self.skip_to_delim("]"); // comprehension qualifiers
        if !self.is_eof() {
            self.pos += 1;
        }
        let span = self.span_from(start);
        if complete {
            Expr::List(elems, span)
        } else {
            Expr::Opaque(elems, span)
        }
    }

    /// `then` / `else` may be preceded by a semicolon inside `do` (DoAndIfThenElse).
    fn eat_branch_keyword(&mut self, kw: &str) -> bool {
        let next_is_kw = self
            .tokens
            .get(self.pos + 1)
            .map(|t| is_real(t, TokenKind::Keyword, kw))
            .unwrap_or(false);
        if self.at_semi() && next_is_kw {
            self.pos += 1;
        }
        let found = self.at_kw(kw);
        if found {
            self.pos += 1;
        }
        found
    }

    fn parse_if(&mut self) -> Expr {
        let start = self.pos;
        self.pos += 1;
        if self.at_sym("|") {
            // MultiWayIf
            while self.at_sym("|") || self.at_arrow() || self.at_sym("<-") || !self.at_expr_end() {
                self.skip_group();
            }
            return Expr::Opaque(Vec::new(), self.span_from(start));
        }
        let cond = self.parse_expr();
        if !self.eat_branch_keyword("then") {
            return Expr::Opaque(vec![cond], self.span_from(start));
        }
        let then_b = self.parse_expr();
        if !self.eat_branch_keyword("else") {
            return Expr::Opaque(vec![cond, then_b], self.span_from(start));
        }
        let else_b = self.parse_expr();
        Expr::If {
            cond: Box::new(cond),
            then_branch: Box::new(then_b),
            else_branch: Box::new(else_b),
            span: self.span_from(start),
        }
    }

    fn parse_lambda(&mut self) -> Expr {
        let start = self.pos;
        self.pos += 1;
        // `\case` / `\cases`
        let opens_block = self
            .tokens
            .get(self.pos + 1)
            .map(|t| t.kind == LayoutTokenKind::VirtualOpenBrace || t.text == "{")
            .unwrap_or(false);
        let at_cases = self.peek().map(|t| t.text == "cases").unwrap_or(false);
        if self.at_kw("case") || (at_cases && opens_block) {
            let scrutinee = Expr::Unknown(String::new(), self.span_from(self.pos));
            self.pos += 1;
            let alts = self.parse_alts();
            return Expr::Case {
                scrutinee: Box::new(scrutinee),
                alts,
                span: self.span_from(start),
            };
        }

        let params_start = self.pos;
        while !self.at_arrow() && (!self.at_expr_end() || self.at_sym("|")) {
            self.skip_group();
        }
        let params = self.tokens[params_start..self.pos]
            .iter()
            .map(|t| t.text.clone())
            .collect();
        if !self.at_arrow() {
            return Expr::Opaque(Vec::new(), self.span_from(start));
        }
        self.pos += 1;
        let body = self.parse_expr();
        Expr::Lambda {
            params,
            body: Box::new(body),
            span: self.span_from(start),
        }
    }

    fn parse_do(&mut self) -> Expr {
        let start = self.pos;
        self.pos += 1;
        if self.at_block_open() {
            self.pos += 1;
        }
        let mut stmts = Vec::new();
        while !self.is_eof() && !self.at_block_close() && !self.at_implicit_block_end() {
            if self.at_semi() {
                self.pos += 1;
                continue;
            }
            let stmt_start = self.pos;
            if self.at_kw("let") {
                self.pos += 1;
                if self.at_block_open() {
                    self.skip_group();
                }
                let raw = self.tokens[stmt_start + 1..self.pos]
                    .iter()
                    .filter(|t| !t.is_virtual())
                    .map(|t| t.text.as_str())
                    .collect::<Vec<_>>()
                    .join(" ");
                stmts.push(DoStmt::Let { raw, span: self.span_from(stmt_start) });
                if self.at_kw("in") {
                    self.pos += 1;
                    let expr = self.parse_expr();
                    let span = expr.span();
                    stmts.push(DoStmt::Expr { expr, span });
                }
            } else if let Some(arrow) = self.find_bind_arrow() {
                let pat = self.tokens[stmt_start..arrow]
                    .iter()
                    .map(|t| t.text.as_str())
                    .collect::<Vec<_>>()
                    .join(" ");
                self.pos = arrow + 1;
                let expr = self.parse_expr();
                stmts.push(DoStmt::Bind { pat, expr, span: self.span_from(stmt_start) });
            } else {
                let expr = self.parse_expr();
                let span = expr.span();
                stmts.push(DoStmt::Expr { expr, span });
            }
            if self.pos == stmt_start {
                self.pos += 1;
            }
        }
        if self.at_block_close() {
            self.pos += 1;
        }
        Expr::Do(stmts, self.span_from(start))
    }

    /// Position of the `<-` of the statement at the cursor, if it is a bind.
    fn find_bind_arrow(&self) -> Option<usize> {
        let mut probe = ExprParser { tokens: self.tokens, pos: self.pos };
        while !probe.is_eof() && !probe.at_semi() && !probe.at_block_close() {
            if probe.at_sym("<-") || probe.at_sym("←") {
                return Some(probe.pos);
            }
            if probe.at_sym("|") || probe.at_sym("=") || probe.at_arrow() {
                return None;
            }
            probe.skip_group();
        }
        None
    }

    fn parse_case(&mut self) -> Expr {
        let start = self.pos;
        self.pos += 1;
        let scrutinee = self.parse_expr();
        if !self.at_kw("of") {
            return Expr::Opaque(vec![scrutinee], self.span_from(start));
        }
        self.pos += 1;
        let alts = self.parse_alts();
        Expr::Case {
            scrutinee: Box::new(scrutinee),
            alts,
            span: self.span_from(start),
        }
    }

    fn parse_alts(&mut self) -> Vec<CaseAlt> {
        if self.at_block_open() {
            self.pos += 1;
        }
        let mut alts = Vec::new();
        while !self.is_eof() && !self.at_block_close() && !self.at_implicit_block_end() {
            if self.at_semi() {
                self.pos += 1;
                continue;
            }
            if self.at_kw("where") {
                self.pos += 1;
                if self.at_block_open() {
                    self.skip_group();
                }
                continue;
            }
            let alt_start = self.pos;
            while !self.is_eof() && !self.at_arrow() && !self.at_semi() && !self.at_block_close() {
                self.skip_group();
            }
            if !self.at_arrow() {
                continue;
            }
            let pattern = self.tokens[alt_start..self.pos]
                .iter()
                .map(|t| t.text.as_str())
                .collect::<Vec<_>>()
                .join(" ");
            self.pos += 1;
            let expr = self.parse_expr();
            alts.push(CaseAlt { pattern, expr, span: self.span_from(alt_start) });
        }
        if self.at_block_close() {
            self.pos += 1;
        }
        alts
    }

    fn parse_let(&mut self) -> Expr {
        let start = self.pos;
        self.pos += 1;
        let bindings_start = self.pos;
        if self.at_block_open() {
            self.skip_group();
        }
        let bindings_span = self.span_from(bindings_start);
        if self.at_semi() {
            self.pos += 1;
        }
        if !self.at_kw("in") {
            return Expr::Opaque(Vec::new(), self.span_from(start));
        }
        self.pos += 1;
        let body = self.parse_expr();
        Expr::Let {
            bindings_span,
            body: Box::new(body),
            span: self.span_from(start),
        }
    }
}

fn is_real(t: &LayoutToken, kind: TokenKind, text: &str) -> bool {
    t.text == text && t.kind == LayoutTokenKind::Real(kind)
}
