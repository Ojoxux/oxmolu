//! Lossless GHC-compatible Haskell lexical scanner.
//! Supports Haskell 2010 plus CPP directives, QuasiQuotes, Template Haskell quotes,
//! MagicHash, UnboxedTuples, OverloadedLabels, UnicodeSyntax, nested comments, and pragmas.

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Span {
    pub start: usize,
    pub end: usize,
    pub line: usize,
    pub col: usize,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TokenKind {
    Ident,
    ConIdent,
    Keyword,
    Number,
    StringLit,
    CharLit,
    Symbol,
    Delimiter,
    LineComment,
    BlockComment,
    Pragma,
    CppDirective,
    QuasiQuote,
    ThQuote,
    Label,
    Whitespace,
    Newline,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Token {
    pub kind: TokenKind,
    pub text: String,
    pub span: Span,
}

impl Token {
    pub fn line(&self) -> usize {
        self.span.line
    }

    pub fn col(&self) -> usize {
        self.span.col
    }
}

const KEYWORDS: &[&str] = &[
    "case", "class", "data", "default", "deriving", "do", "else", "forall", "foreign", "if",
    "import", "in", "infix", "infixl", "infixr", "instance", "let", "module", "newtype", "of",
    "qualified", "then", "type", "where", "∀",
];

const CPP_KEYWORDS: &[&str] = &[
    "if", "ifdef", "ifndef", "else", "elif", "endif", "define", "undef", "include", "line",
    "error", "warning", "pragma",
];

pub fn is_keyword(s: &str) -> bool {
    KEYWORDS.contains(&s)
}

fn is_ident_start(c: char) -> bool {
    c.is_alphabetic() || c == '_'
}

fn is_ident_continue(c: char) -> bool {
    c.is_alphanumeric() || c == '_' || c == '\''
}

fn is_unicode_symbol(c: char) -> bool {
    matches!(c, '→' | '∷' | '⇒' | '←' | 'λ' | '∘' | '≠' | '≤' | '≥' | '★')
}

fn is_symbol_char(c: char) -> bool {
    matches!(
        c,
        '!' | '#'
            | '$'
            | '%'
            | '&'
            | '*'
            | '+'
            | '.'
            | '/'
            | '<'
            | '='
            | '>'
            | '?'
            | '@'
            | '\\'
            | '^'
            | '|'
            | '-'
            | '~'
            | ':'
    ) || is_unicode_symbol(c)
}

fn is_delimiter(c: char) -> bool {
    matches!(c, '(' | ')' | '[' | ']' | '{' | '}' | ',' | ';' | '`')
}

/// Check whether `#` at column 1 actually introduces a CPP preprocessor directive
/// (avoiding false positives on `#)` or `#overloadedLabel` at column 1).
fn is_cpp_directive_at(chars: &[(usize, char)], hash_idx: usize) -> bool {
    let mut j = hash_idx + 1;
    while j < chars.len() && (chars[j].1 == ' ' || chars[j].1 == '\t') {
        j += 1;
    }
    let start = j;
    while j < chars.len() && chars[j].1.is_ascii_alphabetic() {
        j += 1;
    }
    if start == j {
        return false;
    }
    let word: String = chars[start..j].iter().map(|&(_, c)| c).collect();
    CPP_KEYWORDS.contains(&word.as_str())
}

/// Tokenize Haskell source code into a lossless stream of tokens with exact byte spans.
pub fn tokenize(input: &str) -> Vec<Token> {
    let chars: Vec<(usize, char)> = input.char_indices().collect();
    let len = chars.len();
    let mut i = 0usize;
    let mut line = 1usize;
    let mut col = 1usize;
    let mut tokens = Vec::new();

    let byte_at = |idx: usize| -> usize {
        if idx < chars.len() {
            chars[idx].0
        } else {
            input.len()
        }
    };

    while i < len {
        let (start_byte, c) = chars[i];
        let start_line = line;
        let start_col = col;

        // Newline (\r\n or \n or \r)
        if c == '\n' {
            i += 1;
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::Newline,
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            line += 1;
            col = 1;
            continue;
        }
        if c == '\r' {
            if i + 1 < len && chars[i + 1].1 == '\n' {
                i += 2;
            } else {
                i += 1;
            }
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::Newline,
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            line += 1;
            col = 1;
            continue;
        }

        // Horizontal whitespace
        if c == ' ' || c == '\t' {
            while i < len && (chars[i].1 == ' ' || chars[i].1 == '\t') {
                i += 1;
                col += 1;
            }
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::Whitespace,
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // CPP preprocessor directive (`#ifdef`, `#include`, `#define`, etc.) at column 1
        if c == '#' && col == 1 && is_cpp_directive_at(&chars, i) {
            while i < len {
                if chars[i].1 == '\\' {
                    if i + 1 < len && chars[i + 1].1 == '\n' {
                        i += 2;
                        line += 1;
                        col = 1;
                        continue;
                    }
                    if i + 2 < len && chars[i + 1].1 == '\r' && chars[i + 2].1 == '\n' {
                        i += 3;
                        line += 1;
                        col = 1;
                        continue;
                    }
                }
                if chars[i].1 == '\n' || chars[i].1 == '\r' {
                    break;
                }
                i += 1;
                col += 1;
            }
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::CppDirective,
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // Nested block comment or pragma: {- ... -} / {-# ... #-}
        if c == '{' && i + 1 < len && chars[i + 1].1 == '-' {
            let is_pragma = i + 2 < len && chars[i + 2].1 == '#';
            let mut depth = 1usize;
            i += 2;
            col += 2;
            while i < len && depth > 0 {
                if chars[i].1 == '{' && i + 1 < len && chars[i + 1].1 == '-' {
                    depth += 1;
                    i += 2;
                    col += 2;
                } else if chars[i].1 == '-' && i + 1 < len && chars[i + 1].1 == '}' {
                    depth -= 1;
                    i += 2;
                    col += 2;
                } else if chars[i].1 == '\n' {
                    i += 1;
                    line += 1;
                    col = 1;
                } else {
                    i += 1;
                    col += 1;
                }
            }
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: if is_pragma {
                    TokenKind::Pragma
                } else {
                    TokenKind::BlockComment
                },
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // Line comment: `--` not followed by a symbol char
        if c == '-' && i + 1 < len && chars[i + 1].1 == '-' {
            let mut j = i + 2;
            while j < len && chars[j].1 == '-' {
                j += 1;
            }
            let is_line_comment = j >= len || !is_symbol_char(chars[j].1);
            if is_line_comment {
                while i < len && chars[i].1 != '\n' && chars[i].1 != '\r' {
                    i += 1;
                    col += 1;
                }
                let end_byte = byte_at(i);
                tokens.push(Token {
                    kind: TokenKind::LineComment,
                    text: input[start_byte..end_byte].to_string(),
                    span: Span {
                        start: start_byte,
                        end: end_byte,
                        line: start_line,
                        col: start_col,
                    },
                });
                continue;
            }
        }

        // QuasiQuote or Template Haskell Oxford bracket: `[quoter| ... |]` or `[| ... |]`
        // Guard against spaceless list comprehensions like `[x|x<-xs]`.
        if c == '[' {
            let mut j = i + 1;
            let mut valid_quoter = true;
            if j < len && chars[j].1 != '|' {
                if !is_ident_start(chars[j].1) {
                    valid_quoter = false;
                } else {
                    j += 1;
                    while j < len
                        && (is_ident_continue(chars[j].1)
                            || (chars[j].1 == '.'
                                && j + 1 < len
                                && is_ident_start(chars[j + 1].1)))
                    {
                        j += 1;
                    }
                }
            }
            if valid_quoter
                && j < len
                && chars[j].1 == '|'
                && !(j + 1 < len && chars[j + 1].1 == ']')
            {
                let has_quoter = j > i + 1;
                let mut k = j + 1;
                let mut k_line = line;
                let mut k_col = col + (j - i) + 1;
                let mut closed = false;
                let mut looks_like_comprehension = false;
                while k < len {
                    if chars[k].1 == '|' && k + 1 < len && chars[k + 1].1 == ']' {
                        k += 2;
                        k_col += 2;
                        closed = true;
                        break;
                    }
                    if has_quoter
                        && chars[k].1 == '<'
                        && k + 1 < len
                        && chars[k + 1].1 == '-'
                    {
                        // Likely `[x|x<-xs]` if a `]` appears without `|]` on the same line
                        let mut m = k + 2;
                        while m < len && chars[m].1 != '\n' && chars[m].1 != ']' {
                            if chars[m].1 == '|' && m + 1 < len && chars[m + 1].1 == ']' {
                                break;
                            }
                            m += 1;
                        }
                        if m < len && chars[m].1 == ']' && !(m > 0 && chars[m - 1].1 == '|') {
                            looks_like_comprehension = true;
                            break;
                        }
                    }
                    if chars[k].1 == '\n' {
                        k_line += 1;
                        k_col = 1;
                    } else {
                        k_col += 1;
                    }
                    k += 1;
                }
                if closed && !looks_like_comprehension {
                    i = k;
                    line = k_line;
                    col = k_col;
                    let end_byte = byte_at(i);
                    tokens.push(Token {
                        kind: TokenKind::QuasiQuote,
                        text: input[start_byte..end_byte].to_string(),
                        span: Span {
                            start: start_byte,
                            end: end_byte,
                            line: start_line,
                            col: start_col,
                        },
                    });
                    continue;
                }
            }
        }

        // Unboxed tuple/sum delimiters `(#` and `#)`
        if c == '(' && i + 1 < len && chars[i + 1].1 == '#' {
            i += 2;
            col += 2;
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::Delimiter,
                text: "(#".to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }
        if c == '#' && i + 1 < len && chars[i + 1].1 == ')' {
            i += 2;
            col += 2;
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::Delimiter,
                text: "#)".to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // OverloadedLabel `#field`
        if c == '#' && i + 1 < len && chars[i + 1].1.is_lowercase() {
            i += 1;
            col += 1;
            while i < len && is_ident_continue(chars[i].1) {
                i += 1;
                col += 1;
            }
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::Label,
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // String literal
        if c == '"' {
            i += 1;
            col += 1;
            while i < len {
                let ch = chars[i].1;
                if ch == '\\' && i + 1 < len {
                    if chars[i + 1].1 == '\n' {
                        i += 2;
                        line += 1;
                        col = 1;
                    } else if chars[i + 1].1 == '\r' && i + 2 < len && chars[i + 2].1 == '\n' {
                        i += 3;
                        line += 1;
                        col = 1;
                    } else {
                        i += 2;
                        col += 2;
                    }
                } else if ch == '"' {
                    i += 1;
                    col += 1;
                    break;
                } else if ch == '\n' {
                    i += 1;
                    line += 1;
                    col = 1;
                } else {
                    i += 1;
                    col += 1;
                }
            }
            if i < len && chars[i].1 == '#' {
                i += 1;
                col += 1;
            }
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::StringLit,
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // Char literal vs Template Haskell quote (`'name` / `''Type` / `'[]`)
        if c == '\'' {
            if i + 1 < len && chars[i + 1].1 == '\'' && i + 2 < len && is_ident_start(chars[i + 2].1) {
                i += 2;
                col += 2;
                while i < len && is_ident_continue(chars[i].1) {
                    i += 1;
                    col += 1;
                }
                let end_byte = byte_at(i);
                tokens.push(Token {
                    kind: TokenKind::ThQuote,
                    text: input[start_byte..end_byte].to_string(),
                    span: Span {
                        start: start_byte,
                        end: end_byte,
                        line: start_line,
                        col: start_col,
                    },
                });
                continue;
            }

            if i + 1 < len && chars[i + 1].1 == '\\' {
                i += 2;
                col += 2;
                if i < len && chars[i].1 != '\n' {
                    i += 1;
                    col += 1;
                }
                while i < len && chars[i].1 != '\'' && chars[i].1 != '\n' {
                    i += 1;
                    col += 1;
                }
                if i < len && chars[i].1 == '\'' {
                    i += 1;
                    col += 1;
                }
                if i < len && chars[i].1 == '#' {
                    i += 1;
                    col += 1;
                }
                let end_byte = byte_at(i);
                tokens.push(Token {
                    kind: TokenKind::CharLit,
                    text: input[start_byte..end_byte].to_string(),
                    span: Span {
                        start: start_byte,
                        end: end_byte,
                        line: start_line,
                        col: start_col,
                    },
                });
                continue;
            }

            if i + 2 < len && chars[i + 1].1 != '\n' && chars[i + 1].1 != '\'' && chars[i + 2].1 == '\'' {
                i += 3;
                col += 3;
                if i < len && chars[i].1 == '#' {
                    i += 1;
                    col += 1;
                }
                let end_byte = byte_at(i);
                tokens.push(Token {
                    kind: TokenKind::CharLit,
                    text: input[start_byte..end_byte].to_string(),
                    span: Span {
                        start: start_byte,
                        end: end_byte,
                        line: start_line,
                        col: start_col,
                    },
                });
                continue;
            }

            if i + 1 < len && is_ident_start(chars[i + 1].1) {
                i += 1;
                col += 1;
                while i < len && is_ident_continue(chars[i].1) {
                    i += 1;
                    col += 1;
                }
                let end_byte = byte_at(i);
                tokens.push(Token {
                    kind: TokenKind::ThQuote,
                    text: input[start_byte..end_byte].to_string(),
                    span: Span {
                        start: start_byte,
                        end: end_byte,
                        line: start_line,
                        col: start_col,
                    },
                });
                continue;
            }

            i += 1;
            col += 1;
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::ThQuote,
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // Numbers (including scientific notation like 1.0e+3 / 1e-5)
        if c.is_ascii_digit() {
            let is_hex = c == '0'
                && i + 1 < len
                && matches!(chars[i + 1].1, 'x' | 'X');
            i += 1;
            col += 1;
            while i < len {
                let ch = chars[i].1;
                let is_exp_sign = !is_hex
                    && matches!(ch, '+' | '-')
                    && i > 0
                    && matches!(chars[i - 1].1, 'e' | 'E')
                    && i + 1 < len
                    && chars[i + 1].1.is_ascii_digit();
                if ch.is_ascii_alphanumeric()
                    || ch == '_'
                    || is_exp_sign
                    || (ch == '.' && i + 1 < len && chars[i + 1].1.is_ascii_digit())
                {
                    i += 1;
                    col += 1;
                } else {
                    break;
                }
            }
            while i < len && chars[i].1 == '#' {
                i += 1;
                col += 1;
            }
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::Number,
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // Identifiers, constructors, keywords, qualified names, MagicHash
        if is_ident_start(c) {
            let starts_upper = c.is_uppercase();
            i += 1;
            col += 1;
            while i < len && is_ident_continue(chars[i].1) {
                i += 1;
                col += 1;
            }
            if starts_upper {
                while i + 1 < len && chars[i].1 == '.' && is_ident_start(chars[i + 1].1) {
                    i += 1;
                    col += 1;
                    while i < len && is_ident_continue(chars[i].1) {
                        i += 1;
                        col += 1;
                    }
                }
            }
            while i < len && chars[i].1 == '#' {
                i += 1;
                col += 1;
            }
            let end_byte = byte_at(i);
            let text = input[start_byte..end_byte].to_string();
            let kind = if is_keyword(&text) {
                TokenKind::Keyword
            } else if text
                .rsplit('.')
                .next()
                .and_then(|seg| seg.chars().next())
                .map(|ch| ch.is_uppercase())
                .unwrap_or(false)
            {
                TokenKind::ConIdent
            } else {
                TokenKind::Ident
            };
            tokens.push(Token {
                kind,
                text,
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // Delimiters
        if is_delimiter(c) {
            i += 1;
            col += 1;
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::Delimiter,
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // Symbolic operators (keep lambda `\` separate from bang/lazy pattern `!` / `~`)
        if is_symbol_char(c) {
            if c == '\\' && i + 1 < len && matches!(chars[i + 1].1, '!' | '~') {
                i += 1;
                col += 1;
            } else {
                while i < len && is_symbol_char(chars[i].1) {
                    i += 1;
                    col += 1;
                }
            }
            let end_byte = byte_at(i);
            tokens.push(Token {
                kind: TokenKind::Symbol,
                text: input[start_byte..end_byte].to_string(),
                span: Span {
                    start: start_byte,
                    end: end_byte,
                    line: start_line,
                    col: start_col,
                },
            });
            continue;
        }

        // Fallback
        i += 1;
        col += 1;
        let end_byte = byte_at(i);
        tokens.push(Token {
            kind: TokenKind::Symbol,
            text: input[start_byte..end_byte].to_string(),
            span: Span {
                start: start_byte,
                end: end_byte,
                line: start_line,
                col: start_col,
            },
        });
    }

    tokens
}

pub fn code_tokens(tokens: &[Token]) -> Vec<&Token> {
    tokens
        .iter()
        .filter(|t| {
            !matches!(
                t.kind,
                TokenKind::Whitespace
                    | TokenKind::Newline
                    | TokenKind::LineComment
                    | TokenKind::BlockComment
                    | TokenKind::Pragma
                    | TokenKind::CppDirective
            )
        })
        .collect()
}
