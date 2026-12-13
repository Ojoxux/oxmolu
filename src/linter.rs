//! AST + lexical Haskell linter with 20 HLint/GHC-inspired rules,
//! HLint ignore pragma compatibility, and safe auto-fix patches.

use std::collections::{HashMap, HashSet};
use std::fmt;

use crate::ast::{Decl, DoStmt, Expr, Module};
use crate::config::Config;
use crate::lexer::{code_tokens, tokenize, Span, Token, TokenKind};
use crate::layout::{resolve_layout, LayoutToken, LayoutTokenKind};
use crate::parser::parse_module;
use crate::pragma::IgnoreDirectives;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Severity {
    Error,
    Warning,
    Hint,
}

impl Severity {
    pub fn as_sarif_level(&self) -> &'static str {
        match self {
            Severity::Error => "error",
            Severity::Warning => "warning",
            Severity::Hint => "note",
        }
    }
}

impl fmt::Display for Severity {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Severity::Error => write!(f, "error"),
            Severity::Warning => write!(f, "warning"),
            Severity::Hint => write!(f, "hint"),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Fix {
    pub start: usize,
    pub end: usize,
    pub replacement: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub file: Option<String>,
    pub line: usize,
    pub col: usize,
    pub end_line: usize,
    pub end_col: usize,
    pub severity: Severity,
    pub rule_id: &'static str,
    pub rule_name: &'static str,
    pub message: String,
    pub suggestion: Option<String>,
    pub fix: Option<Fix>,
}

impl fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let loc = match &self.file {
            Some(path) => format!("{}:{}:{}", path, self.line, self.col),
            None => format!("<stdin>:{}:{}", self.line, self.col),
        };
        write!(
            f,
            "{}: {} [{} {}]: {}",
            loc, self.severity, self.rule_id, self.rule_name, self.message
        )?;
        if let Some(sug) = &self.suggestion {
            write!(f, "\n  suggestion: {}", sug)?;
        }
        Ok(())
    }
}

fn hlint_alias_for(rule_id: &str) -> &'static str {
    match rule_id {
        "HS001" => "Redundant if",
        "HS002" => "Use null",
        "HS003" => "Redundant bracket",
        "HS004" => "Use map once",
        "HS005" => "Eta reduce",
        "HS006" => "Avoid partial",
        "HS007" => "Missing type signature",
        "HS008" => "Tab character",
        "HS009" => "Line too long",
        "HS010" => "Trailing whitespace",
        "HS011" => "Duplicate import",
        "HS012" => "Use notElem",
        "HS013" => "Avoid foldl",
        "HS014" => "Use concatMap",
        "HS015" => "Use any",
        "HS016" => "Use print",
        "HS017" => "Redundant do",
        "HS018" => "Redundant if",
        "HS019" => "Use /=",
        "HS020" => "Use fmap",
        _ => "",
    }
}

/// Lint Haskell source code using both lexical checks and AST traversal,
/// respecting `{- HLINT ignore ... -}` and `{-# ANN ... "HLint: ignore ..." #-}`.
pub fn lint_source(source: &str, file: Option<&str>, config: &Config) -> Vec<Diagnostic> {
    let mut diags = Vec::new();
    let file_opt = file.map(|s| s.to_string());

    let tokens = tokenize(source);
    let ignores = IgnoreDirectives::from_tokens(&tokens);
    let module = parse_module(&tokens);
    let code = code_tokens(&tokens);

    let decl_ranges: Vec<(usize, usize, &str)> = module
        .decls
        .iter()
        .filter_map(|d| match d {
            Decl::FunBind { name, span, .. } if !name.is_empty() => {
                Some((span.start, span.end, name.as_str()))
            }
            _ => None,
        })
        .collect();

    check_line_rules(source, &tokens, &file_opt, config, &mut diags);
    check_module_rules(&module, source, &file_opt, config, &ignores, &mut diags);
    check_partial_functions(&code, &decl_ranges, &ignores, &file_opt, config, &mut diags);
    check_avoid_foldl_and_liftm(&code, &decl_ranges, &ignores, &file_opt, config, &mut diags);

    // Filter out diagnostics disabled by Config aliases or module-level HLint ignore pragmas.
    diags.retain(|d| {
        let alias = hlint_alias_for(d.rule_id);
        config.is_rule_enabled_with_aliases(d.rule_id, d.rule_name, alias)
            && !ignores.is_ignored(None, d.rule_id, d.rule_name, alias)
    });

    // `fmap = liftM` must not become `fmap = fmap`: withhold fixes that bring in a name this
    // file binds itself. The diagnostic stays.
    let bound = bound_names(&code);
    for d in &mut diags {
        let introduces_bound_name = d.fix.as_ref().map_or(false, |fix| {
            let original = tokenize(&source[fix.start..fix.end]);
            tokenize(&fix.replacement).iter().any(|t| {
                matches!(t.kind, TokenKind::Ident | TokenKind::Symbol)
                    && bound.contains(t.text.as_str())
                    && !original.iter().any(|o| o.text == t.text)
            })
        });
        if introduces_bound_name {
            d.fix = None;
        }
    }

    diags.sort_by(|a, b| {
        a.line
            .cmp(&b.line)
            .then_with(|| a.col.cmp(&b.col))
            .then_with(|| a.rule_id.cmp(b.rule_id))
    });
    diags.dedup_by(|a, b| a.line == b.line && a.col == b.col && a.rule_id == b.rule_id);
    diags
}

/// Names on the left-hand side of `=`, or on a line whose guards follow on the next one.
/// Over-approximates (parameters are included).
fn bound_names<'a>(code: &[&'a Token]) -> HashSet<&'a str> {
    let is_symbol = |t: &Token, s: &str| t.kind == TokenKind::Symbol && t.text == s;
    let mut names = HashSet::new();
    let lines: Vec<&[&'a Token]> = code.chunk_by(|a, b| a.line() == b.line()).collect();
    for (idx, line) in lines.iter().enumerate() {
        let guards_follow = lines
            .get(idx + 1)
            .map(|next| is_symbol(next[0], "|"))
            .unwrap_or(false);
        if !guards_follow && !line.iter().any(|t| is_symbol(t, "=")) {
            continue;
        }
        names.extend(
            line.iter()
                .take_while(|t| !is_symbol(t, "=") && !is_symbol(t, "|"))
                .filter(|t| matches!(t.kind, TokenKind::Ident | TokenKind::Symbol))
                .map(|t| t.text.as_str()),
        );
    }
    names
}

/// Lint and fix until nothing changes, since a fix can expose another one
/// (`if length xs == 0 then True else False` -> `null xs`).
/// Returns the fixed source, the number of fixes, and the remaining diagnostics.
pub fn fix_source(
    source: &str,
    file: Option<&str>,
    config: &Config,
) -> (String, usize, Vec<Diagnostic>) {
    const MAX_ROUNDS: usize = 20;
    let mut current = source.to_string();
    let mut total = 0usize;
    let mut diags = lint_source(&current, file, config);
    for _ in 0..MAX_ROUNDS {
        let (fixed, count) = apply_fixes(&current, &diags);
        if count == 0 || fixed == current {
            break;
        }
        total += count;
        current = fixed;
        diags = lint_source(&current, file, config);
    }
    (current, total, diags)
}

/// Apply the fixes attached to `diagnostics`, skipping any that would change the layout
/// structure of the surrounding code or drop a comment.
pub fn apply_fixes(source: &str, diagnostics: &[Diagnostic]) -> (String, usize) {
    let mut whitespace_fixes: Vec<&Fix> = Vec::new();
    let mut code_fixes: Vec<&Fix> = Vec::new();
    for d in diagnostics {
        if let Some(fix) = &d.fix {
            let valid = fix.start <= fix.end
                && source.is_char_boundary(fix.start)
                && source.is_char_boundary(fix.end);
            if !valid {
                continue;
            }
            if matches!(d.rule_id, "HS008" | "HS010") {
                whitespace_fixes.push(fix);
            } else {
                code_fixes.push(fix);
            }
        }
    }

    // Apply back to front so that earlier offsets stay valid.
    code_fixes.sort_by(|a, b| b.start.cmp(&a.start).then_with(|| b.end.cmp(&a.end)));
    let mut accepted: Vec<Fix> = Vec::new();
    let mut out = source.to_string();
    let mut last_start = usize::MAX;
    for fix in code_fixes {
        if fix.end > last_start {
            continue;
        }
        let fix = pad_fix(source, fix);
        if let Some(fixed) = apply_code_fix(&out, &fix) {
            out = fixed;
            last_start = fix.start;
            accepted.push(fix);
        }
    }

    let code_count = accepted.len();
    whitespace_fixes.retain(|w| accepted.iter().all(|c| w.end <= c.start || w.start >= c.end));
    accepted.extend(whitespace_fixes.into_iter().cloned());
    accepted.sort_by(|a, b| b.start.cmp(&a.start));
    let mut with_whitespace = source.to_string();
    for fix in &accepted {
        with_whitespace.replace_range(fix.start..fix.end, &fix.replacement);
    }
    if same_layout(&out, &with_whitespace) {
        (with_whitespace, accepted.len())
    } else {
        (out, code_count)
    }
}

/// Keep the replacement from fusing with adjacent tokens, e.g. `return(x)` -> `return x`.
fn pad_fix(source: &str, fix: &Fix) -> Fix {
    let mut replacement = fix.replacement.clone();
    let before = source[..fix.start].chars().next_back();
    let after = source[fix.end..].chars().next();
    if before.map(|c| !c.is_whitespace() && !"([{,;`".contains(c)).unwrap_or(false) {
        replacement.insert(0, ' ');
    }
    if after.map(|c| !c.is_whitespace() && !")]},;`".contains(c)).unwrap_or(false) {
        replacement.push(' ');
    }
    Fix { replacement, ..fix.clone() }
}

fn apply_code_fix(source: &str, fix: &Fix) -> Option<String> {
    let mut fixed = source.to_string();
    fixed.replace_range(fix.start..fix.end, &fix.replacement);

    let old_tokens = tokenize(source);
    let new_tokens = tokenize(&fixed);
    let comments = |toks: &[Token]| {
        toks.iter()
            .filter(|t| matches!(t.kind, TokenKind::LineComment | TokenKind::BlockComment))
            .count()
    };
    if comments(&old_tokens) != comments(&new_tokens) {
        return None;
    }

    // Everything outside the replaced range must keep its tokens and its block structure.
    let old_layout = resolve_layout(&old_tokens);
    let new_layout = resolve_layout(&new_tokens);
    let new_end = fix.start + fix.replacement.len();
    let unchanged = same_tokens(
        old_layout.iter().filter(|t| t.span.start < fix.start),
        new_layout.iter().filter(|t| t.span.start < fix.start),
    ) && same_tokens(
        old_layout.iter().filter(|t| t.span.start >= fix.end),
        new_layout.iter().filter(|t| t.span.start >= new_end),
    );
    // Moving multi-line text shifts columns its own blocks depend on.
    let inner_unchanged = !fix.replacement.contains('\n')
        || block_anchors(&old_layout, fix.start, fix.end)
            == block_anchors(&new_layout, fix.start, new_end);
    (unchanged && inner_unchanged).then_some(fixed)
}

/// Every virtual token in a byte range, paired with the source token it precedes.
fn block_anchors(tokens: &[LayoutToken], start: usize, end: usize) -> Vec<(&LayoutTokenKind, &str)> {
    let mut anchors = Vec::new();
    let mut next_real = "";
    for t in tokens.iter().rev().filter(|t| t.span.start >= start && t.span.start < end) {
        if t.is_virtual() {
            anchors.push((&t.kind, next_real));
        } else {
            next_real = &t.text;
        }
    }
    anchors
}

fn same_tokens<'a>(
    a: impl Iterator<Item = &'a LayoutToken>,
    b: impl Iterator<Item = &'a LayoutToken>,
) -> bool {
    a.map(|t| (&t.kind, &t.text)).eq(b.map(|t| (&t.kind, &t.text)))
}

fn same_layout(a: &str, b: &str) -> bool {
    same_tokens(
        resolve_layout(&tokenize(a)).iter(),
        resolve_layout(&tokenize(b)).iter(),
    )
}

/// Replacement text for each tab, keyed by byte offset. Uses `indent_width` spaces per tab when
/// that keeps the layout intact, and GHC's 8-column tab stops otherwise.
fn tab_replacements(source: &str, indent_width: usize) -> HashMap<usize, String> {
    if !source.contains('\t') {
        return HashMap::new();
    }
    let indent = " ".repeat(indent_width);
    let keeps_layout = same_layout(source, &source.replace('\t', &indent));
    let mut out = HashMap::new();
    let mut col = 0usize;
    for (pos, ch) in source.char_indices() {
        match ch {
            '\n' => col = 0,
            '\t' => {
                let width = 8 - col % 8;
                let spaces = if keeps_layout { indent.clone() } else { " ".repeat(width) };
                out.insert(pos, spaces);
                col += width;
            }
            _ => col += 1,
        }
    }
    out
}

fn check_line_rules(
    source: &str,
    tokens: &[Token],
    file: &Option<String>,
    config: &Config,
    diags: &mut Vec<Diagnostic>,
) {
    // Collect lines inside QuasiQuotes or CPP directives so we don't emit false line warnings on them.
    let mut protected_lines = HashSet::new();
    for tok in tokens {
        if matches!(tok.kind, TokenKind::QuasiQuote | TokenKind::CppDirective) {
            let num_lines = tok.text.matches('\n').count() + 1;
            for l in tok.line()..tok.line() + num_lines {
                protected_lines.insert(l);
            }
        }
    }

    let tabs = tab_replacements(source, config.indent_width);
    let mut offset = 0usize;
    for (idx, raw_line_with_cr) in source.split('\n').enumerate() {
        let line_no = idx + 1;
        let line = raw_line_with_cr.strip_suffix('\r').unwrap_or(raw_line_with_cr);
        let line_bytes = raw_line_with_cr.len();

        if !protected_lines.contains(&line_no) {
            let trimmed_end = line.trim_end_matches(|c| c == ' ' || c == '\t');
            if config.is_rule_enabled("HS008") {
                for (byte_pos, ch) in line.char_indices() {
                    if ch == '\t' {
                        let spaces = tabs.get(&(offset + byte_pos)).cloned().unwrap_or_default();
                        let col = line[..byte_pos].chars().count() + 1;
                        let is_trailing = byte_pos >= trimmed_end.len() && config.is_rule_enabled("HS010");
                        diags.push(Diagnostic {
                            file: file.clone(),
                            line: line_no,
                            col,
                            end_line: line_no,
                            end_col: col + 1,
                            severity: Severity::Warning,
                            rule_id: "HS008",
                            rule_name: "tab-character",
                            message: "Tab character found; tabs can break Haskell's layout rule."
                                .to_string(),
                            suggestion: Some(format!("Replace the tab with {} spaces.", spaces.len())),
                            fix: if is_trailing {
                                None
                            } else {
                                Some(Fix {
                                    start: offset + byte_pos,
                                    end: offset + byte_pos + 1,
                                    replacement: spaces,
                                })
                            },
                        });
                    }
                }
            }

            if config.is_rule_enabled("HS009") {
                let char_len = line.chars().count();
                if char_len > config.max_line_length {
                    diags.push(Diagnostic {
                        file: file.clone(),
                        line: line_no,
                        col: config.max_line_length + 1,
                        end_line: line_no,
                        end_col: char_len + 1,
                        severity: Severity::Warning,
                        rule_id: "HS009",
                        rule_name: "line-too-long",
                        message: format!(
                            "Line is {} characters long (limit: {}).",
                            char_len, config.max_line_length
                        ),
                        suggestion: Some("Wrap or split this line to stay within the limit.".into()),
                        fix: None,
                    });
                }
            }

            if config.is_rule_enabled("HS010") {
                let trimmed = line.trim_end_matches(|c| c == ' ' || c == '\t');
                if trimmed.len() < line.len() {
                    let col = trimmed.chars().count() + 1;
                    let end_col = line.chars().count() + 1;
                    diags.push(Diagnostic {
                        file: file.clone(),
                        line: line_no,
                        col,
                        end_line: line_no,
                        end_col,
                        severity: Severity::Hint,
                        rule_id: "HS010",
                        rule_name: "trailing-whitespace",
                        message: "Trailing whitespace at end of line.".to_string(),
                        suggestion: Some("Remove trailing spaces.".into()),
                        fix: Some(Fix {
                            start: offset + trimmed.len(),
                            end: offset + line.len(),
                            replacement: String::new(),
                        }),
                    });
                }
            }
        }

        offset += line_bytes + 1;
    }
}

fn check_module_rules(
    module: &Module,
    source: &str,
    file: &Option<String>,
    config: &Config,
    ignores: &IgnoreDirectives,
    diags: &mut Vec<Diagnostic>,
) {
    if config.is_rule_enabled("HS011") {
        let mut seen: HashMap<String, usize> = HashMap::new();
        for imp in &module.imports {
            let key = format!("{}:{}", imp.module_name, imp.qualified);
            if let Some(first_line) = seen.get(&key) {
                diags.push(Diagnostic {
                    file: file.clone(),
                    line: imp.span.line,
                    col: imp.span.col,
                    end_line: imp.span.line,
                    end_col: imp.span.col + 6,
                    severity: Severity::Warning,
                    rule_id: "HS011",
                    rule_name: "duplicate-import",
                    message: format!(
                        "Duplicate import of `{}` (already imported on line {}).",
                        imp.module_name, first_line
                    ),
                    suggestion: Some("Merge or remove the duplicate import.".to_string()),
                    fix: None,
                });
            } else {
                seen.insert(key, imp.span.line);
            }
        }
    }

    if config.is_rule_enabled("HS007") {
        let mut signatures = HashSet::new();
        let mut bindings: HashMap<String, Span> = HashMap::new();

        for decl in &module.decls {
            match decl {
                Decl::TypeSig { names, .. } => {
                    for n in names {
                        signatures.insert(n.clone());
                    }
                }
                Decl::FunBind { name, span, .. } => {
                    if !name.is_empty() {
                        bindings.entry(name.clone()).or_insert(*span);
                    }
                }
                _ => {}
            }
        }

        for (name, span) in bindings {
            if !signatures.contains(&name)
                && !ignores.is_ignored(
                    Some(&name),
                    "HS007",
                    "missing-type-signature",
                    hlint_alias_for("HS007"),
                )
            {
                diags.push(Diagnostic {
                    file: file.clone(),
                    line: span.line,
                    col: span.col,
                    end_line: span.line,
                    end_col: span.col + name.chars().count(),
                    severity: Severity::Warning,
                    rule_id: "HS007",
                    rule_name: "missing-type-signature",
                    message: format!("Top-level binding `{}` lacks an explicit type signature.", name),
                    suggestion: Some(format!("Add `{} :: ...` above this definition.", name)),
                    fix: None,
                });
            }
        }
    }

    for decl in &module.decls {
        if let Decl::FunBind { name, expr, extra_exprs, .. } = decl {
            let mut decl_diags = Vec::new();
            lint_expr(expr, source, file, config, &mut decl_diags);
            for extra in extra_exprs {
                lint_expr(extra, source, file, config, &mut decl_diags);
            }
            decl_diags.retain(|d| {
                !ignores.is_ignored(
                    Some(name),
                    d.rule_id,
                    d.rule_name,
                    hlint_alias_for(d.rule_id),
                )
            });
            diags.extend(decl_diags);
        }
    }
}

fn slice_span(source: &str, span: Span) -> &str {
    if span.start <= span.end
        && span.end <= source.len()
        && source.is_char_boundary(span.start)
        && source.is_char_boundary(span.end)
    {
        &source[span.start..span.end]
    } else {
        ""
    }
}

fn unwrap_paren(e: &Expr) -> &Expr {
    let mut cur = e;
    while let Expr::Paren(inner, _) = cur {
        cur = inner;
    }
    cur
}

fn is_simple_atom_expr(e: &Expr) -> bool {
    matches!(e, Expr::Var(_, _) | Expr::Con(_, _) | Expr::Lit(_, _))
}

fn lint_expr(
    expr: &Expr,
    source: &str,
    file: &Option<String>,
    config: &Config,
    diags: &mut Vec<Diagnostic>,
) {
    match expr {
        Expr::If {
            cond,
            then_branch,
            else_branch,
            span,
        } => {
            if config.is_rule_enabled("HS001") {
                if let (Expr::Con(t, _), Expr::Con(e, _)) =
                    (unwrap_paren(then_branch), unwrap_paren(else_branch))
                {
                    let cond_txt = slice_span(source, cond.span()).trim();
                    if t == "True" && e == "False" && !cond_txt.is_empty() {
                        diags.push(Diagnostic {
                            file: file.clone(),
                            line: span.line,
                            col: span.col,
                            end_line: span.line,
                            end_col: span.col + 2,
                            severity: Severity::Hint,
                            rule_id: "HS001",
                            rule_name: "redundant-if-bool",
                            message: "Redundant `if ... then True else False`.".to_string(),
                            suggestion: Some(format!("Replace with `{}`.", cond_txt)),
                            fix: Some(Fix {
                                start: span.start,
                                end: span.end,
                                replacement: cond_txt.to_string(),
                            }),
                        });
                    } else if t == "False" && e == "True" && !cond_txt.is_empty() {
                        let repl = if is_simple_atom_expr(cond) {
                            format!("not {}", cond_txt)
                        } else {
                            format!("not ({})", cond_txt)
                        };
                        diags.push(Diagnostic {
                            file: file.clone(),
                            line: span.line,
                            col: span.col,
                            end_line: span.line,
                            end_col: span.col + 2,
                            severity: Severity::Hint,
                            rule_id: "HS001",
                            rule_name: "redundant-if-bool",
                            message: "Redundant `if ... then False else True`.".to_string(),
                            suggestion: Some(format!("Replace with `{}`.", repl)),
                            fix: Some(Fix {
                                start: span.start,
                                end: span.end,
                                replacement: repl,
                            }),
                        });
                    }
                }
            }

            if config.is_rule_enabled("HS018") {
                let t_txt = slice_span(source, then_branch.span()).trim();
                let e_txt = slice_span(source, else_branch.span()).trim();
                if !t_txt.is_empty() && t_txt == e_txt {
                    diags.push(Diagnostic {
                        file: file.clone(),
                        line: span.line,
                        col: span.col,
                        end_line: span.line,
                        end_col: span.col + 2,
                        severity: Severity::Warning,
                        rule_id: "HS018",
                        rule_name: "redundant-if-same",
                        message: "Both branches of `if` evaluate to the same expression."
                            .to_string(),
                        suggestion: Some(format!("Replace with `{}`.", t_txt)),
                        fix: Some(Fix {
                            start: span.start,
                            end: span.end,
                            replacement: t_txt.to_string(),
                        }),
                    });
                }
            }

            if config.is_rule_enabled("HS003") {
                if let Expr::Paren(inner, pspan) = cond.as_ref() {
                    if is_simple_atom_expr(inner) {
                        let inner_txt = slice_span(source, inner.span());
                        diags.push(Diagnostic {
                            file: file.clone(),
                            line: pspan.line,
                            col: pspan.col,
                            end_line: pspan.line,
                            end_col: pspan.col + 1,
                            severity: Severity::Hint,
                            rule_id: "HS003",
                            rule_name: "redundant-bracket",
                            message: format!("Redundant parentheses around `{}`.", inner_txt),
                            suggestion: Some(format!("Remove parentheses: `{}`.", inner_txt)),
                            fix: Some(Fix {
                                start: pspan.start,
                                end: pspan.end,
                                replacement: inner_txt.to_string(),
                            }),
                        });
                    }
                }
            }

            lint_expr(cond, source, file, config, diags);
            lint_expr(then_branch, source, file, config, diags);
            lint_expr(else_branch, source, file, config, diags);
        }

        Expr::Infix { op, lhs, rhs, span } => {
            if config.is_rule_enabled("HS002") && op == "==" {
                if let (Expr::App(fn_e, arg_e, _), Expr::Lit(num, _)) =
                    (unwrap_paren(lhs), unwrap_paren(rhs))
                {
                    if matches!(fn_e.as_ref(), Expr::Var(v, _) if v == "length") && num == "0" {
                        let arg_txt = slice_span(source, arg_e.span());
                        diags.push(Diagnostic {
                            file: file.clone(),
                            line: span.line,
                            col: span.col,
                            end_line: span.line,
                            end_col: span.col + 6,
                            severity: Severity::Warning,
                            rule_id: "HS002",
                            rule_name: "use-null",
                            message: format!(
                                "`length {} == 0` traverses the entire structure.",
                                arg_txt
                            ),
                            suggestion: Some(format!("Use `null {}` instead.", arg_txt)),
                            fix: Some(Fix {
                                start: span.start,
                                end: span.end,
                                replacement: format!("null {}", arg_txt),
                            }),
                        });
                    }
                } else if let (Expr::Lit(num, _), Expr::App(fn_e, arg_e, _)) =
                    (unwrap_paren(lhs), unwrap_paren(rhs))
                {
                    if matches!(fn_e.as_ref(), Expr::Var(v, _) if v == "length") && num == "0" {
                        let arg_txt = slice_span(source, arg_e.span());
                        diags.push(Diagnostic {
                            file: file.clone(),
                            line: span.line,
                            col: span.col,
                            end_line: span.line,
                            end_col: span.col + 1,
                            severity: Severity::Warning,
                            rule_id: "HS002",
                            rule_name: "use-null",
                            message: format!(
                                "`0 == length {}` traverses the entire structure.",
                                arg_txt
                            ),
                            suggestion: Some(format!("Use `null {}` instead.", arg_txt)),
                            fix: Some(Fix {
                                start: span.start,
                                end: span.end,
                                replacement: format!("null {}", arg_txt),
                            }),
                        });
                    }
                }
            }

            lint_operand(lhs, source, file, config, diags);
            if op == "$" && matches!(rhs.as_ref(), Expr::Lambda { .. }) {
                // `f $ \x -> g y x` -> `f $ g y`
                lint_expr(rhs, source, file, config, diags);
            } else {
                lint_operand(rhs, source, file, config, diags);
            }
        }

        Expr::App(func, arg, span) => {
            if config.is_rule_enabled("HS003") {
                if let (Expr::Var(fn_name, _), Expr::Paren(inner, pspan)) =
                    (func.as_ref(), arg.as_ref())
                {
                    if matches!(fn_name.as_str(), "return" | "pure" | "not")
                        && is_simple_atom_expr(inner)
                    {
                        let inner_txt = slice_span(source, inner.span());
                        diags.push(Diagnostic {
                            file: file.clone(),
                            line: pspan.line,
                            col: pspan.col,
                            end_line: pspan.line,
                            end_col: pspan.col + 1,
                            severity: Severity::Hint,
                            rule_id: "HS003",
                            rule_name: "redundant-bracket",
                            message: format!(
                                "Redundant parentheses around `{}` after `{}`.",
                                inner_txt, fn_name
                            ),
                            suggestion: Some(format!("Use `{} {}`.", fn_name, inner_txt)),
                            fix: Some(Fix {
                                start: pspan.start,
                                end: pspan.end,
                                replacement: inner_txt.to_string(),
                            }),
                        });
                    }
                }
            }

            if config.is_rule_enabled("HS004") {
                if let Expr::App(map1, f_expr, _) = func.as_ref() {
                    if matches!(map1.as_ref(), Expr::Var(v, _) if v == "map") {
                        if let Expr::Paren(inner_app, _) = arg.as_ref() {
                            if let Expr::App(inner_lhs, xs_expr, _) = inner_app.as_ref() {
                                if let Expr::App(map2, g_expr, _) = inner_lhs.as_ref() {
                                    if matches!(map2.as_ref(), Expr::Var(v, _) if v == "map") {
                                        let f_txt = slice_span(source, f_expr.span());
                                        let g_txt = slice_span(source, g_expr.span());
                                        let xs_txt = slice_span(source, xs_expr.span());
                                        let repl = format!("map ({} . {}) {}", f_txt, g_txt, xs_txt);
                                        diags.push(Diagnostic {
                                            file: file.clone(),
                                            line: span.line,
                                            col: span.col,
                                            end_line: span.line,
                                            end_col: span.col + 3,
                                            severity: Severity::Hint,
                                            rule_id: "HS004",
                                            rule_name: "map-fusion",
                                            message:
                                                "Nested `map` allocates an intermediate list."
                                                    .to_string(),
                                            suggestion: Some(format!("Use `{}`.", repl)),
                                            fix: Some(Fix {
                                                start: span.start,
                                                end: span.end,
                                                replacement: repl,
                                            }),
                                        });
                                    }
                                }
                            }
                        }
                    }
                }
            }

            if let Expr::Var(fn_name, _) = func.as_ref() {
                if fn_name == "not" {
                    if let Expr::Paren(inner, _) = arg.as_ref() {
                        if config.is_rule_enabled("HS012") {
                            if let Expr::App(elem_lhs, xs_expr, _) = inner.as_ref() {
                                if let Expr::App(elem_fn, x_expr, _) = elem_lhs.as_ref() {
                                    if matches!(elem_fn.as_ref(), Expr::Var(v, _) if v == "elem") {
                                        let x_txt = slice_span(source, x_expr.span());
                                        let xs_txt = slice_span(source, xs_expr.span());
                                        let repl = format!("notElem {} {}", x_txt, xs_txt);
                                        diags.push(Diagnostic {
                                            file: file.clone(),
                                            line: span.line,
                                            col: span.col,
                                            end_line: span.line,
                                            end_col: span.col + 3,
                                            severity: Severity::Hint,
                                            rule_id: "HS012",
                                            rule_name: "use-not-elem",
                                            message: "Negated `elem` can be simplified.".to_string(),
                                            suggestion: Some(format!("Use `{}`.", repl)),
                                            fix: Some(Fix {
                                                start: span.start,
                                                end: span.end,
                                                replacement: repl,
                                            }),
                                        });
                                    }
                                }
                            }
                        }

                        if config.is_rule_enabled("HS019") {
                            if let Expr::Infix { op, lhs, rhs, .. } = inner.as_ref() {
                                if op == "==" || op == "/=" {
                                    let flipped = if op == "==" { "/=" } else { "==" };
                                    let l_txt = slice_span(source, lhs.span());
                                    let r_txt = slice_span(source, rhs.span());
                                    let repl = format!("({} {} {})", l_txt, flipped, r_txt);
                                    diags.push(Diagnostic {
                                        file: file.clone(),
                                        line: span.line,
                                        col: span.col,
                                        end_line: span.line,
                                        end_col: span.col + 3,
                                        severity: Severity::Hint,
                                        rule_id: "HS019",
                                        rule_name: "use-neq-eq",
                                        message: format!("Negated `{}` can be simplified.", op),
                                        suggestion: Some(format!("Use `{}`.", repl)),
                                        fix: Some(Fix {
                                            start: span.start,
                                            end: span.end,
                                            replacement: repl,
                                        }),
                                    });
                                }
                            }
                        }
                    }
                }

                if matches!(fn_name.as_str(), "concat" | "or" | "and") {
                    if let Expr::Paren(inner, _) = arg.as_ref() {
                        if let Expr::App(map_lhs, xs_expr, _) = inner.as_ref() {
                            if let Expr::App(map_fn, f_expr, _) = map_lhs.as_ref() {
                                if matches!(map_fn.as_ref(), Expr::Var(v, _) if v == "map") {
                                    let f_txt = slice_span(source, f_expr.span());
                                    let xs_txt = slice_span(source, xs_expr.span());
                                    if fn_name == "concat" && config.is_rule_enabled("HS014") {
                                        let repl = format!("concatMap {} {}", f_txt, xs_txt);
                                        diags.push(Diagnostic {
                                            file: file.clone(),
                                            line: span.line,
                                            col: span.col,
                                            end_line: span.line,
                                            end_col: span.col + 6,
                                            severity: Severity::Hint,
                                            rule_id: "HS014",
                                            rule_name: "use-concat-map",
                                            message: "`concat (map ...)` allocates an intermediate list.".to_string(),
                                            suggestion: Some(format!("Use `{}`.", repl)),
                                            fix: Some(Fix {
                                                start: span.start,
                                                end: span.end,
                                                replacement: repl,
                                            }),
                                        });
                                    } else if (fn_name == "or" || fn_name == "and")
                                        && config.is_rule_enabled("HS015")
                                    {
                                        let target = if fn_name == "or" { "any" } else { "all" };
                                        let repl = format!("{} {} {}", target, f_txt, xs_txt);
                                        diags.push(Diagnostic {
                                            file: file.clone(),
                                            line: span.line,
                                            col: span.col,
                                            end_line: span.line,
                                            end_col: span.col + fn_name.len(),
                                            severity: Severity::Hint,
                                            rule_id: "HS015",
                                            rule_name: "use-any-all",
                                            message: format!(
                                                "`{} (map ...)` can be fused into `{}`.",
                                                fn_name, target
                                            ),
                                            suggestion: Some(format!("Use `{}`.", repl)),
                                            fix: Some(Fix {
                                                start: span.start,
                                                end: span.end,
                                                replacement: repl,
                                            }),
                                        });
                                    }
                                }
                            }
                        }
                    }
                }

                if fn_name == "putStrLn" && config.is_rule_enabled("HS016") {
                    if let Expr::Paren(inner, _) = arg.as_ref() {
                        if let Expr::App(show_fn, x_expr, _) = inner.as_ref() {
                            if matches!(show_fn.as_ref(), Expr::Var(v, _) if v == "show") {
                                let x_txt = slice_span(source, x_expr.span());
                                let repl = format!("print {}", x_txt);
                                diags.push(Diagnostic {
                                    file: file.clone(),
                                    line: span.line,
                                    col: span.col,
                                    end_line: span.line,
                                    end_col: span.col + 8,
                                    severity: Severity::Hint,
                                    rule_id: "HS016",
                                    rule_name: "use-print",
                                    message: "`putStrLn (show x)` can be simplified.".to_string(),
                                    suggestion: Some(format!("Use `{}`.", repl)),
                                    fix: Some(Fix {
                                        start: span.start,
                                        end: span.end,
                                        replacement: repl,
                                    }),
                                });
                            }
                        }
                    }
                }
            }

            lint_expr(func, source, file, config, diags);
            lint_operand(arg, source, file, config, diags);
        }

        Expr::Lambda { params, body, span } => {
            if config.is_rule_enabled("HS005") && params.len() == 1 {
                let param = &params[0];
                if let Expr::App(f_expr, arg_expr, _) = body.as_ref() {
                    if let Expr::Var(arg_name, _) = arg_expr.as_ref() {
                        if arg_name == param {
                            let f_txt = slice_span(source, f_expr.span());
                            if !expr_mentions_var(f_expr, param, source) && !f_txt.is_empty() {
                                diags.push(Diagnostic {
                                    file: file.clone(),
                                    line: span.line,
                                    col: span.col,
                                    end_line: span.line,
                                    end_col: span.col + 1,
                                    severity: Severity::Hint,
                                    rule_id: "HS005",
                                    rule_name: "eta-reduce",
                                    message: format!(
                                        "Lambda `\\{} -> {} {}` can be eta-reduced.",
                                        param, f_txt, param
                                    ),
                                    suggestion: Some(format!("Replace with `{}`.", f_txt)),
                                    fix: Some(Fix {
                                        start: span.start,
                                        end: span.end,
                                        replacement: f_txt.to_string(),
                                    }),
                                });
                            }
                        }
                    }
                }
            }
            lint_expr(body, source, file, config, diags);
        }

        Expr::Paren(inner, pspan) => {
            if config.is_rule_enabled("HS003") {
                if let Expr::Paren(double_inner, _) = inner.as_ref() {
                    let inner_txt = slice_span(source, double_inner.span());
                    if !inner_txt.is_empty() {
                        diags.push(Diagnostic {
                            file: file.clone(),
                            line: pspan.line,
                            col: pspan.col,
                            end_line: pspan.line,
                            end_col: pspan.col + 1,
                            severity: Severity::Hint,
                            rule_id: "HS003",
                            rule_name: "redundant-bracket",
                            message: "Redundant double parentheses `((...))`.".to_string(),
                            suggestion: Some(format!("Use `({})`.", inner_txt)),
                            fix: Some(Fix {
                                start: pspan.start,
                                end: pspan.end,
                                replacement: format!("({})", inner_txt),
                            }),
                        });
                    }
                }
            }
            let first_new = diags.len();
            lint_expr(inner, source, file, config, diags);
            if matches!(inner.as_ref(), Expr::If { .. } | Expr::Lambda { .. }) {
                // `(\x -> f x)` -> `f` rather than `(f)`
                for fix in diags[first_new..].iter_mut().filter_map(|d| d.fix.as_mut()) {
                    if fix.start == inner.span().start
                        && fix.end == inner.span().end
                        && is_atomic_text(&fix.replacement)
                    {
                        fix.start = pspan.start;
                        fix.end = pspan.end;
                    }
                }
            }
        }

        Expr::Tuple(elems, _) | Expr::List(elems, _) => {
            for e in elems {
                lint_expr(e, source, file, config, diags);
            }
        }

        Expr::Do(stmts, do_span) => {
            if config.is_rule_enabled("HS017") && stmts.len() == 2 {
                if let (
                    DoStmt::Bind { pat, expr: act_expr, .. },
                    DoStmt::Expr { expr: ret_expr, .. },
                ) = (&stmts[0], &stmts[1])
                {
                    if let Expr::App(ret_fn, ret_arg, _) = ret_expr {
                        if matches!(ret_fn.as_ref(), Expr::Var(v, _) if v == "return" || v == "pure")
                        {
                            if matches!(ret_arg.as_ref(), Expr::Var(v, _) if v == pat) {
                                let act_txt = slice_span(source, act_expr.span());
                                diags.push(Diagnostic {
                                    file: file.clone(),
                                    line: do_span.line,
                                    col: do_span.col,
                                    end_line: do_span.line,
                                    end_col: do_span.col + 2,
                                    severity: Severity::Hint,
                                    rule_id: "HS017",
                                    rule_name: "redundant-do",
                                    message: format!(
                                        "Redundant `do` block: `{} <- ...; return {}` is equivalent to the action itself.",
                                        pat, pat
                                    ),
                                    suggestion: Some(format!("Replace with `{}`.", act_txt)),
                                    fix: None,
                                });
                            }
                        }
                    }
                }
            }
            for s in stmts {
                match s {
                    DoStmt::Bind { expr, .. } | DoStmt::Expr { expr, .. } => {
                        lint_expr(expr, source, file, config, diags);
                    }
                    DoStmt::Let { .. } => {}
                }
            }
        }

        Expr::Case { scrutinee, alts, .. } => {
            lint_expr(scrutinee, source, file, config, diags);
            for alt in alts {
                lint_expr(&alt.expr, source, file, config, diags);
            }
        }

        Expr::Let { body, .. } => {
            lint_expr(body, source, file, config, diags);
        }

        Expr::Opaque(parts, _) => {
            for part in parts {
                lint_operand(part, source, file, config, diags);
            }
        }

        Expr::Var(_, _) | Expr::Con(_, _) | Expr::Lit(_, _) | Expr::Unknown(_, _) => {}
    }
}

/// Lint an expression that has operators or a function around it. A fix replacing the whole
/// operand is parenthesized unless it is a single token or already bracketed.
fn lint_operand(
    expr: &Expr,
    source: &str,
    file: &Option<String>,
    config: &Config,
    diags: &mut Vec<Diagnostic>,
) {
    let first_new = diags.len();
    lint_expr(expr, source, file, config, diags);
    if !matches!(expr, Expr::If { .. } | Expr::Lambda { .. }) {
        return;
    }
    let span = expr.span();
    for fix in diags[first_new..].iter_mut().filter_map(|d| d.fix.as_mut()) {
        if fix.start == span.start && fix.end == span.end && !is_atomic_text(&fix.replacement) {
            fix.replacement = format!("({})", fix.replacement);
        }
    }
}

fn is_atomic_text(text: &str) -> bool {
    let tokens = tokenize(text);
    let mut depth = 0usize;
    for (idx, tok) in tokens.iter().enumerate() {
        if tok.kind == TokenKind::Delimiter {
            match tok.text.as_str() {
                "(" | "[" => depth += 1,
                ")" | "]" => depth = depth.saturating_sub(1),
                _ => {}
            }
        }
        if depth == 0 {
            return idx + 1 == tokens.len();
        }
    }
    false
}

/// Whether `target` occurs anywhere in the source of `expr`. Deliberately ignores shadowing:
/// a false positive only costs a hint, a false negative would produce a wrong fix.
fn expr_mentions_var(expr: &Expr, target: &str, source: &str) -> bool {
    slice_span(source, expr.span())
        .split(|c: char| !c.is_alphanumeric() && c != '_' && c != '\'')
        .any(|word| word == target)
}

fn decl_name_at<'a>(decl_ranges: &'a [(usize, usize, &'a str)], byte_pos: usize) -> Option<&'a str> {
    decl_ranges
        .iter()
        .find(|(s, e, _)| byte_pos >= *s && byte_pos <= *e)
        .map(|(_, _, name)| *name)
}

fn check_partial_functions(
    code: &[&Token],
    decl_ranges: &[(usize, usize, &str)],
    ignores: &IgnoreDirectives,
    file: &Option<String>,
    config: &Config,
    diags: &mut Vec<Diagnostic>,
) {
    if !config.is_rule_enabled("HS006") {
        return;
    }

    let partial_advice: &[(&str, &str)] = &[
        ("head", "Pattern match on `(x:_)` or use `Data.Maybe.listToMaybe`."),
        ("tail", "Pattern match on `(_:xs)` or use `drop 1`."),
        ("init", "Pattern match or handle empty lists explicitly."),
        ("last", "Pattern match or use a total helper returning `Maybe`."),
        ("fromJust", "Pattern match on `Just`/`Nothing` or use `fromMaybe`."),
        ("undefined", "Replace `undefined` with a concrete implementation or `Either`/`Maybe`."),
        ("error", "Prefer returning `Maybe` or `Either` instead of calling `error`."),
    ];

    let mut import_lines = HashSet::new();
    for tok in code {
        if tok.col() == 1 && tok.kind == TokenKind::Keyword && tok.text == "import" {
            import_lines.insert(tok.line());
        }
    }

    for (idx, tok) in code.iter().enumerate() {
        if tok.kind != TokenKind::Ident || import_lines.contains(&tok.line()) {
            continue;
        }
        if tok.col() == 1 || tok.text.contains("NonEmpty.") {
            continue;
        }
        let base_name = tok.text.rsplit('.').next().unwrap_or(&tok.text);
        if let Some((_, advice)) = partial_advice.iter().find(|(name, _)| *name == base_name) {
            let is_sig_name = code
                .get(idx + 1)
                .map(|t| t.kind == TokenKind::Symbol && t.text == "::")
                .unwrap_or(false);
            if is_sig_name {
                continue;
            }
            let decl_name = decl_name_at(decl_ranges, tok.span.start);
            if ignores.is_ignored(decl_name, "HS006", "avoid-partial", hlint_alias_for("HS006")) {
                continue;
            }
            diags.push(Diagnostic {
                file: file.clone(),
                line: tok.line(),
                col: tok.col(),
                end_line: tok.line(),
                end_col: tok.col() + tok.text.chars().count(),
                severity: Severity::Warning,
                rule_id: "HS006",
                rule_name: "avoid-partial",
                message: format!("Partial function `{}` can crash at runtime.", tok.text),
                suggestion: Some((*advice).to_string()),
                fix: None,
            });
        }
    }
}

fn check_avoid_foldl_and_liftm(
    code: &[&Token],
    decl_ranges: &[(usize, usize, &str)],
    ignores: &IgnoreDirectives,
    file: &Option<String>,
    config: &Config,
    diags: &mut Vec<Diagnostic>,
) {
    let mut import_lines = HashSet::new();
    for tok in code {
        if tok.col() == 1 && tok.kind == TokenKind::Keyword && tok.text == "import" {
            import_lines.insert(tok.line());
        }
    }

    for tok in code {
        if tok.kind != TokenKind::Ident || import_lines.contains(&tok.line()) {
            continue;
        }
        let decl_name = decl_name_at(decl_ranges, tok.span.start);
        if config.is_rule_enabled("HS013")
            && tok.text == "foldl"
            && !ignores.is_ignored(decl_name, "HS013", "avoid-foldl", hlint_alias_for("HS013"))
        {
            diags.push(Diagnostic {
                file: file.clone(),
                line: tok.line(),
                col: tok.col(),
                end_line: tok.line(),
                end_col: tok.col() + 5,
                severity: Severity::Warning,
                rule_id: "HS013",
                rule_name: "avoid-foldl",
                message: "`foldl` builds thunks and can cause space leaks.".to_string(),
                suggestion: Some("Use strict `Data.List.foldl'` instead.".to_string()),
                fix: None,
            });
        }

        if config.is_rule_enabled("HS020")
            && tok.text == "liftM"
            && !ignores.is_ignored(decl_name, "HS020", "use-fmap", hlint_alias_for("HS020"))
        {
            diags.push(Diagnostic {
                file: file.clone(),
                line: tok.line(),
                col: tok.col(),
                end_line: tok.line(),
                end_col: tok.col() + 5,
                severity: Severity::Hint,
                rule_id: "HS020",
                rule_name: "use-fmap",
                message: "`liftM` is a legacy alias for `fmap`.".to_string(),
                suggestion: Some("Replace with `fmap`.".to_string()),
                fix: Some(Fix {
                    start: tok.span.start,
                    end: tok.span.end,
                    replacement: "fmap".to_string(),
                }),
            });
        }
    }
}
