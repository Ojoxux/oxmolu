//! Haskell 2010 off-side rule (layout) resolver.
//! Converts indentation-sensitive layout (`where`, `let`, `do`, `of`) into explicit
//! virtual `{`, `;`, `}` tokens, including layout blocks nested inside parentheses.

use crate::lexer::{Span, Token, TokenKind};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LayoutTokenKind {
    Real(TokenKind),
    VirtualOpenBrace,
    VirtualSemicolon,
    VirtualCloseBrace,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LayoutToken {
    pub kind: LayoutTokenKind,
    pub text: String,
    pub span: Span,
}

impl LayoutToken {
    pub fn is_virtual(&self) -> bool {
        !matches!(self.kind, LayoutTokenKind::Real(_))
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum LayoutContext {
    Implicit {
        indent: usize,
        paren_depth: usize,
        is_let: bool,
    },
    Explicit {
        paren_depth: usize,
    },
}

impl LayoutContext {
    fn paren_depth(&self) -> usize {
        match *self {
            LayoutContext::Implicit { paren_depth, .. } => paren_depth,
            LayoutContext::Explicit { paren_depth } => paren_depth,
        }
    }
}

/// Columns as GHC sees them: tab stops are 8 characters apart.
fn layout_columns(tokens: &[Token]) -> Vec<usize> {
    let mut col = 1usize;
    tokens
        .iter()
        .map(|tok| {
            let start = col;
            for ch in tok.text.chars() {
                col = match ch {
                    '\n' => 1,
                    '\t' => (col - 1) / 8 * 8 + 9,
                    _ => col + 1,
                };
            }
            start
        })
        .collect()
}

/// Whether `sig[i]` is followed by a layout block, including `\case`, `mdo`, `rec` and
/// qualified `M.do`.
pub(crate) fn opens_layout_block(sig: &[&Token], i: usize) -> bool {
    let tok = sig[i];
    let prev = sig[..i].iter().rev().find(|t| t.kind != TokenKind::Newline);
    let after_lambda = prev.map(|t| t.text == "\\").unwrap_or(false);
    match tok.kind {
        TokenKind::Keyword => match tok.text.as_str() {
            "where" | "let" | "do" | "of" => true,
            "case" => after_lambda,
            _ => false,
        },
        TokenKind::Ident => match tok.text.as_str() {
            "mdo" => true,
            "cases" => after_lambda,
            "rec" => {
                // Only as a statement: first on its line or first in a `do` block
                let starts_stmt = i == 0
                    || sig[i - 1].kind == TokenKind::Newline
                    || prev.map(|t| matches!(t.text.as_str(), "do" | "mdo" | ";" | "{")).unwrap_or(false);
                let next = sig[i + 1..].iter().find(|t| t.kind != TokenKind::Newline);
                starts_stmt && next.map(|t| t.kind != TokenKind::Symbol).unwrap_or(false)
            }
            text => text.ends_with(".do") || text.ends_with(".mdo"),
        },
        _ => false,
    }
}

/// Apply Haskell's layout algorithm to a token stream.
pub fn resolve_layout(tokens: &[Token]) -> Vec<LayoutToken> {
    let mut out = Vec::new();
    let mut stack: Vec<LayoutContext> = Vec::new();
    let mut expect_layout_block = false;
    let mut expect_let_block = false;
    let mut at_line_start = true;
    let mut paren_depth: usize = 0;

    let (sig, cols): (Vec<&Token>, Vec<usize>) = tokens
        .iter()
        .zip(layout_columns(tokens))
        .filter(|(t, _)| {
            !matches!(
                t.kind,
                TokenKind::Whitespace
                    | TokenKind::LineComment
                    | TokenKind::BlockComment
                    | TokenKind::Pragma
                    | TokenKind::CppDirective
            )
        })
        .unzip();

    let mut i = 0;
    while i < sig.len() && sig[i].kind == TokenKind::Newline {
        i += 1;
    }

    if i < sig.len() {
        let first = sig[i];
        if !((first.kind == TokenKind::Keyword && first.text == "module")
            || (first.kind == TokenKind::Delimiter && first.text == "{"))
        {
            stack.push(LayoutContext::Implicit {
                indent: cols[i],
                paren_depth: 0,
                is_let: false,
            });
            out.push(LayoutToken {
                kind: LayoutTokenKind::VirtualOpenBrace,
                text: "{".to_string(),
                span: first.span,
            });
            at_line_start = false;
        }
    }

    while i < sig.len() {
        let tok = sig[i];
        if tok.kind == TokenKind::Newline {
            at_line_start = true;
            i += 1;
            continue;
        }

        if expect_layout_block {
            let is_let = expect_let_block;
            expect_layout_block = false;
            expect_let_block = false;
            if tok.kind == TokenKind::Delimiter && tok.text == "{" {
                stack.push(LayoutContext::Explicit { paren_depth });
                out.push(LayoutToken {
                    kind: LayoutTokenKind::Real(tok.kind.clone()),
                    text: tok.text.clone(),
                    span: tok.span,
                });
                at_line_start = false;
                i += 1;
                continue;
            } else {
                let new_col = cols[i];
                let prev_col = stack
                    .iter()
                    .rev()
                    .find_map(|c| match c {
                        LayoutContext::Implicit { indent, paren_depth: pd, .. } if *pd == paren_depth => {
                            Some(*indent)
                        }
                        _ => None,
                    })
                    .unwrap_or(0);

                if new_col > prev_col {
                    stack.push(LayoutContext::Implicit {
                        indent: new_col,
                        paren_depth,
                        is_let,
                    });
                    out.push(LayoutToken {
                        kind: LayoutTokenKind::VirtualOpenBrace,
                        text: "{".to_string(),
                        span: tok.span,
                    });
                } else {
                    out.push(LayoutToken {
                        kind: LayoutTokenKind::VirtualOpenBrace,
                        text: "{".to_string(),
                        span: tok.span,
                    });
                    out.push(LayoutToken {
                        kind: LayoutTokenKind::VirtualCloseBrace,
                        text: "}".to_string(),
                        span: tok.span,
                    });
                }
            }
        }

        if at_line_start {
            let col = cols[i];
            while let Some(&LayoutContext::Implicit {
                indent,
                paren_depth: ctx_pd,
                ..
            }) = stack.last()
            {
                if ctx_pd != paren_depth {
                    break;
                }
                if col < indent {
                    stack.pop();
                    out.push(LayoutToken {
                        kind: LayoutTokenKind::VirtualCloseBrace,
                        text: "}".to_string(),
                        span: tok.span,
                    });
                } else if col == indent {
                    out.push(LayoutToken {
                        kind: LayoutTokenKind::VirtualSemicolon,
                        text: ";".to_string(),
                        span: tok.span,
                    });
                    break;
                } else {
                    break;
                }
            }
        }
        at_line_start = false;

        if tok.kind == TokenKind::Delimiter {
            match tok.text.as_str() {
                "(" | "[" | "(#" => paren_depth += 1,
                ")" | "]" | "#)" => {
                    // Close any implicit layout blocks opened inside this parenthesized group
                    while let Some(top) = stack.last() {
                        if top.paren_depth() >= paren_depth && paren_depth > 0 {
                            if matches!(top, LayoutContext::Implicit { .. }) {
                                stack.pop();
                                out.push(LayoutToken {
                                    kind: LayoutTokenKind::VirtualCloseBrace,
                                    text: "}".to_string(),
                                    span: tok.span,
                                });
                            } else {
                                break;
                            }
                        } else {
                            break;
                        }
                    }
                    paren_depth = paren_depth.saturating_sub(1);
                }
                "{" => stack.push(LayoutContext::Explicit { paren_depth }),
                "}" => {
                    while let Some(top) = stack.pop() {
                        if matches!(top, LayoutContext::Explicit { .. }) {
                            break;
                        }
                        out.push(LayoutToken {
                            kind: LayoutTokenKind::VirtualCloseBrace,
                            text: "}".to_string(),
                            span: tok.span,
                        });
                    }
                }
                _ => {}
            }
        }

        if tok.kind == TokenKind::Keyword && tok.text == "in" {
            let has_open_implicit_let = stack
                .iter()
                .rev()
                .take_while(|c| matches!(c, LayoutContext::Implicit { paren_depth: pd, .. } if *pd == paren_depth))
                .any(|c| matches!(c, LayoutContext::Implicit { is_let: true, .. }));
            if has_open_implicit_let {
                while let Some(LayoutContext::Implicit { is_let, .. }) = stack.last().copied() {
                    stack.pop();
                    out.push(LayoutToken {
                        kind: LayoutTokenKind::VirtualCloseBrace,
                        text: "}".to_string(),
                        span: tok.span,
                    });
                    if is_let {
                        break;
                    }
                }
            }
        }

        out.push(LayoutToken {
            kind: LayoutTokenKind::Real(tok.kind.clone()),
            text: tok.text.clone(),
            span: tok.span,
        });

        if opens_layout_block(&sig, i) {
            expect_layout_block = true;
            expect_let_block = tok.text == "let";
        }

        i += 1;
    }

    if let Some(last_span) = sig.last().map(|t| t.span) {
        if expect_layout_block {
            out.push(LayoutToken {
                kind: LayoutTokenKind::VirtualOpenBrace,
                text: "{".to_string(),
                span: last_span,
            });
            out.push(LayoutToken {
                kind: LayoutTokenKind::VirtualCloseBrace,
                text: "}".to_string(),
                span: last_span,
            });
        }
        while let Some(ctx) = stack.pop() {
            if matches!(ctx, LayoutContext::Implicit { .. }) {
                out.push(LayoutToken {
                    kind: LayoutTokenKind::VirtualCloseBrace,
                    text: "}".to_string(),
                    span: last_span,
                });
            }
        }
    }

    out
}
