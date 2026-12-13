//! Layout-preserving, GHC-compatible Haskell formatter with non-destructive safety checks.

use crate::config::Config;
use crate::layout::{opens_layout_block, resolve_layout, LayoutToken, LayoutTokenKind};
use crate::lexer::{tokenize, Token, TokenKind};
use crate::pragma::LanguageExtensions;

/// Format Haskell source code according to `config`.
pub fn format_source(source: &str, config: &Config) -> String {
    if source.is_empty() {
        return String::new();
    }

    let normalized = source.replace("\r\n", "\n").replace('\r', "\n");
    let tokens = tokenize(&normalized);
    let exts = LanguageExtensions::from_tokens(&tokens);

    // Prefer the full style; back off step by step while the layout would change.
    let has_tabs = normalized.contains('\t');
    for tabs in [Tabs::Width(config.indent_width), Tabs::Stops] {
        if tabs == Tabs::Stops && !has_tabs {
            break;
        }
        for keep_block_lines in [false, true] {
            let result = render(&tokens, config, &exts, tabs, keep_block_lines);
            if preserves_layout(&tokens, &result) {
                return result;
            }
        }
    }
    normalized
}

/// How leading tabs are expanded.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Tabs {
    /// A fixed number of spaces per tab.
    Width(usize),
    /// GHC's tab stops, which keep every column as the compiler sees it.
    Stops,
}

/// Format once. With `keep_block_lines`, lines that open a layout block and put its first token
/// on the same line keep their inner spacing, since that token's column fixes the block's indent.
fn render(
    tokens: &[Token],
    config: &Config,
    exts: &LanguageExtensions,
    tabs: Tabs,
    keep_block_lines: bool,
) -> String {
    let raw_lines = split_tokens_into_lines(tokens);
    let mut formatted_lines: Vec<String> = Vec::with_capacity(raw_lines.len());

    for line_tokens in raw_lines {
        if line_tokens.iter().any(|t| {
            t.text.contains('\n')
                || matches!(t.kind, TokenKind::CppDirective | TokenKind::QuasiQuote)
        }) {
            let raw: String = line_tokens.iter().map(|t| t.text.as_str()).collect();
            for sub in raw.split('\n') {
                let mut s = if line_tokens
                    .iter()
                    .any(|t| matches!(t.kind, TokenKind::CppDirective | TokenKind::QuasiQuote))
                {
                    sub.to_string()
                } else {
                    expand_leading_tabs(sub, tabs)
                };
                if config.trim_trailing_whitespace
                    && !line_tokens.iter().any(|t| t.kind == TokenKind::QuasiQuote)
                {
                    s = s.trim_end_matches(|c| c == ' ' || c == '\t').to_string();
                }
                formatted_lines.push(s);
            }
        } else if keep_block_lines && opens_block_inline(&line_tokens) {
            let raw: String = line_tokens.iter().map(|t| t.text.as_str()).collect();
            let line = expand_leading_tabs(&raw, tabs);
            formatted_lines.push(if config.trim_trailing_whitespace {
                line.trim_end_matches(|c| c == ' ' || c == '\t').to_string()
            } else {
                line
            });
        } else {
            let line = format_single_line(&line_tokens, config, exts, tabs);
            if line.chars().count() > config.max_line_length {
                let wrapped = try_wrap_long_line(&line, config);
                formatted_lines.extend(wrapped);
            } else {
                formatted_lines.push(line);
            }
        }
    }

    if config.sort_imports {
        sort_import_blocks(&mut formatted_lines, config.group_imports);
    }

    let mut collapsed: Vec<String> = Vec::with_capacity(formatted_lines.len());
    let mut consecutive_blanks = 0usize;
    for line in formatted_lines {
        if line.trim().is_empty() {
            if collapsed.is_empty() {
                continue;
            }
            consecutive_blanks += 1;
            if consecutive_blanks <= config.max_blank_lines {
                collapsed.push(String::new());
            }
        } else {
            consecutive_blanks = 0;
            collapsed.push(line);
        }
    }

    while collapsed.last().map(|l| l.is_empty()).unwrap_or(false) {
        collapsed.pop();
    }

    let mut result = collapsed.join("\n");
    if config.ensure_final_newline && !result.is_empty() {
        result.push('\n');
    }

    result
}

fn opens_block_inline(line_tokens: &[Token]) -> bool {
    let sig: Vec<&Token> = line_tokens
        .iter()
        .filter(|t| {
            !matches!(
                t.kind,
                TokenKind::Whitespace | TokenKind::LineComment | TokenKind::BlockComment
            )
        })
        .collect();
    (0..sig.len().saturating_sub(1)).any(|i| opens_layout_block(&sig, i))
}

/// Whether `formatted` has the same tokens in the same order and the same block structure as
/// the original. Only imports, and the items inside one import, may be reordered.
fn preserves_layout(original: &[Token], formatted: &str) -> bool {
    let before = resolve_layout(original);
    let after = resolve_layout(&tokenize(formatted));
    split_imports(&before) == split_imports(&after)
}

type TokenKey<'a> = (&'a LayoutTokenKind, &'a str);

fn split_imports(tokens: &[LayoutToken]) -> (Vec<TokenKey<'_>>, Vec<Vec<&str>>) {
    let mut rest = Vec::new();
    let mut imports: Vec<Vec<&str>> = Vec::new();
    let mut in_import = false;
    let mut at_decl_start = true;
    for t in tokens {
        let separator = t.is_virtual() || t.text == ";" || t.text == "{" || t.text == "}";
        if separator {
            in_import = false;
        } else if at_decl_start && t.text == "import" {
            in_import = true;
            imports.push(Vec::new());
        }
        match imports.last_mut() {
            Some(import) if in_import => import.push(&t.text),
            _ => rest.push((&t.kind, t.text.as_str())),
        }
        at_decl_start = separator;
    }
    for import in &mut imports {
        import.sort_unstable();
    }
    imports.sort_unstable();
    (rest, imports)
}

fn split_tokens_into_lines(tokens: &[Token]) -> Vec<Vec<Token>> {
    let mut lines: Vec<Vec<Token>> = vec![Vec::new()];
    for tok in tokens {
        if tok.kind == TokenKind::Newline {
            lines.push(Vec::new());
        } else if let Some(cur) = lines.last_mut() {
            cur.push(tok.clone());
        }
    }
    lines
}

fn expand_leading_tabs(s: &str, tabs: Tabs) -> String {
    let rest = s.trim_start_matches(|c| c == ' ' || c == '\t');
    let mut width = 0usize;
    for ch in s[..s.len() - rest.len()].chars() {
        width += match (ch, tabs) {
            ('\t', Tabs::Width(w)) => w,
            ('\t', Tabs::Stops) => 8 - width % 8,
            _ => 1,
        };
    }
    format!("{}{}", " ".repeat(width), rest)
}

fn format_single_line(
    tokens: &[Token],
    config: &Config,
    exts: &LanguageExtensions,
    tabs: Tabs,
) -> String {
    if tokens.is_empty() {
        return String::new();
    }

    let mut idx = 0;
    let mut indent = String::new();
    while idx < tokens.len() && tokens[idx].kind == TokenKind::Whitespace {
        indent.push_str(&expand_leading_tabs(&tokens[idx].text, tabs));
        idx += 1;
    }

    if idx >= tokens.len() {
        return String::new();
    }

    let mut items: Vec<(&Token, bool)> = Vec::new();
    let mut saw_ws = false;
    while idx < tokens.len() {
        let tok = &tokens[idx];
        if tok.kind == TokenKind::Whitespace {
            saw_ws = true;
        } else {
            items.push((tok, saw_ws));
            saw_ws = false;
        }
        idx += 1;
    }

    if items.is_empty() {
        return String::new();
    }

    if items.len() == 1
        && matches!(
            items[0].0.kind,
            TokenKind::LineComment | TokenKind::BlockComment | TokenKind::Pragma
        )
    {
        let body = if config.trim_trailing_whitespace {
            items[0].0.text.trim_end_matches(|c| c == ' ' || c == '\t')
        } else {
            items[0].0.text.as_str()
        };
        return format!("{}{}", indent, body);
    }

    let mut out = String::new();
    out.push_str(&indent);

    for pos in 0..items.len() {
        let (tok, had_ws_before) = items[pos];
        let prev = if pos > 0 { Some(items[pos - 1].0) } else { None };
        let next = items.get(pos + 1).map(|(t, _)| *t);

        if pos > 0 {
            let need_space = should_insert_space(prev.unwrap(), tok, next, had_ws_before, exts);
            if need_space {
                if tok.kind == TokenKind::LineComment {
                    out.push_str("  ");
                } else {
                    out.push(' ');
                }
            }
        }

        out.push_str(&tok.text);
    }

    if config.trim_trailing_whitespace {
        out = out.trim_end_matches(|c| c == ' ' || c == '\t').to_string();
    }
    out
}

fn is_spaced_operator(sym: &str) -> bool {
    matches!(
        sym,
        "::" | "∷"
            | "->"
            | "→"
            | "<-"
            | "←"
            | "=>"
            | "⇒"
            | "="
            | "|"
            | "=="
            | "/="
            | "≠"
            | "<="
            | "≤"
            | ">="
            | "≥"
            | "<"
            | ">"
            | "&&"
            | "||"
            | "++"
            | ">>="
            | ">>"
            | "=<<"
            | "<$>"
            | "<*>"
            | "<|>"
            | "<>"
            | "$"
            | "+"
            | "*"
            | "/"
    )
}

fn is_operator_section(prev: &Token, cur: &Token, next: Option<&Token>) -> bool {
    prev.kind == TokenKind::Delimiter
        && prev.text == "("
        && cur.kind == TokenKind::Symbol
        && next
            .map(|n| n.kind == TokenKind::Delimiter && n.text == ")")
            .unwrap_or(false)
}

fn should_insert_space(
    prev: &Token,
    cur: &Token,
    next: Option<&Token>,
    had_ws_before: bool,
    _exts: &LanguageExtensions,
) -> bool {
    if cur.kind == TokenKind::LineComment || cur.kind == TokenKind::BlockComment {
        return true;
    }
    if prev.kind == TokenKind::BlockComment {
        return true;
    }

    // Joining two symbols can form a new operator, e.g. `\ !x` -> `\!x`
    if prev.kind == TokenKind::Symbol && cur.kind == TokenKind::Symbol && had_ws_before {
        return true;
    }

    if prev.kind == TokenKind::Symbol && prev.text == "@" && !had_ws_before {
        return false;
    }
    if cur.kind == TokenKind::Symbol && cur.text == "@" && !had_ws_before {
        return false;
    }

    if prev.kind == TokenKind::Symbol
        && matches!(prev.text.as_str(), "!" | "~")
        && !had_ws_before
    {
        return false;
    }

    if prev.kind == TokenKind::Delimiter && matches!(prev.text.as_str(), "(#" | "#)") {
        return had_ws_before;
    }
    if cur.kind == TokenKind::Delimiter && matches!(cur.text.as_str(), "(#" | "#)") {
        return had_ws_before;
    }

    if prev.kind == TokenKind::Delimiter && matches!(prev.text.as_str(), "(" | "[") {
        return false;
    }
    if prev.kind == TokenKind::Delimiter && prev.text == "{" {
        return had_ws_before;
    }

    if cur.kind == TokenKind::Delimiter && matches!(cur.text.as_str(), ")" | "]" | "," | ";") {
        return false;
    }
    if cur.kind == TokenKind::Delimiter && cur.text == "}" {
        return had_ws_before;
    }

    if prev.kind == TokenKind::Delimiter && matches!(prev.text.as_str(), "," | ";") {
        return true;
    }

    if prev.kind == TokenKind::Delimiter && prev.text == "`" {
        return had_ws_before;
    }
    if cur.kind == TokenKind::Delimiter && cur.text == "`" {
        return had_ws_before;
    }

    if is_operator_section(prev, cur, next) {
        return false;
    }
    if prev.kind == TokenKind::Symbol && cur.kind == TokenKind::Delimiter && cur.text == ")" {
        return false;
    }

    if prev.kind == TokenKind::Symbol && matches!(prev.text.as_str(), "\\" | "λ") {
        return false;
    }

    if prev.kind == TokenKind::Symbol && prev.text == "-" && !had_ws_before {
        return false;
    }

    // Preserve Template Haskell splices `$(...)` and `$ident` without inserting a space
    if prev.kind == TokenKind::Symbol
        && prev.text == "$"
        && !had_ws_before
        && (cur.kind == TokenKind::Ident
            || (cur.kind == TokenKind::Delimiter && cur.text == "("))
    {
        return false;
    }

    if cur.kind == TokenKind::Symbol && is_spaced_operator(&cur.text) {
        return true;
    }
    if prev.kind == TokenKind::Symbol && is_spaced_operator(&prev.text) {
        return true;
    }

    if prev.kind == TokenKind::Keyword || cur.kind == TokenKind::Keyword {
        return true;
    }

    had_ws_before
}

/// Split top-level type signatures only on ` -> ` at parenthesis/bracket depth 0.
fn split_top_level_arrows(rhs: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let mut depth = 0usize;
    let bytes = rhs.as_bytes();
    let mut last_start = 0usize;
    let mut i = 0usize;

    while i < bytes.len() {
        match bytes[i] {
            b'(' | b'[' | b'{' => depth += 1,
            b')' | b']' | b'}' => depth = depth.saturating_sub(1),
            b' ' if depth == 0 && rhs[i..].starts_with(" -> ") => {
                parts.push(&rhs[last_start..i]);
                i += 4;
                last_start = i;
                continue;
            }
            _ => {}
        }
        i += 1;
    }
    parts.push(&rhs[last_start..]);
    parts
}

fn try_wrap_long_line(line: &str, config: &Config) -> Vec<String> {
    let trimmed = line.trim_start();
    if line.starts_with(' ') || trimmed.contains("--") || !trimmed.contains("::") {
        return vec![line.to_string()];
    }

    let Some((lhs, rhs)) = trimmed.split_once(" :: ") else {
        return vec![line.to_string()];
    };
    let indent = " ".repeat(config.indent_width);
    let parts = split_top_level_arrows(rhs);
    if parts.len() <= 1 {
        return vec![line.to_string()];
    }

    let mut out = Vec::new();
    let mut cur = format!("{} :: {}", lhs, parts[0]);
    for part in &parts[1..] {
        let candidate = format!("{} -> {}", cur, part);
        if candidate.chars().count() <= config.max_line_length {
            cur = candidate;
        } else {
            out.push(cur);
            cur = format!("{}-> {}", indent, part);
        }
    }
    out.push(cur);
    out
}

fn extract_import_info(line: &str) -> Option<(String, bool, String)> {
    if !line.starts_with("import ") {
        return None;
    }
    let toks = tokenize(line);
    // Separate trailing line comment using lexer tokens so operators like `(-->)` are not misread
    let comment_start = toks
        .iter()
        .find(|t| t.kind == TokenKind::LineComment)
        .map(|t| t.span.start);
    let (code_part, comment_part) = match comment_start {
        Some(idx) => (line[..idx].trim_end(), Some(&line[idx..])),
        None => (line, None),
    };

    let open_parens = code_part.chars().filter(|&c| c == '(').count();
    let close_parens = code_part.chars().filter(|&c| c == ')').count();
    if open_parens != close_parens {
        return None;
    }

    let mut sig = toks.iter().filter(|t| {
        !matches!(
            t.kind,
            TokenKind::Whitespace
                | TokenKind::Newline
                | TokenKind::LineComment
                | TokenKind::BlockComment
                | TokenKind::Pragma
        )
    });
    let first = sig.next()?;
    if first.kind != TokenKind::Keyword || first.text != "import" {
        return None;
    }
    let mut qualified = false;
    let mut module_name: Option<String> = None;
    for t in sig {
        if t.kind == TokenKind::Keyword && t.text == "qualified" {
            qualified = true;
            continue;
        }
        if module_name.is_none() {
            if t.kind == TokenKind::StringLit {
                // PackageImports: `import "base" Data.List`
                continue;
            }
            if t.kind == TokenKind::ConIdent {
                module_name = Some(t.text.clone());
                continue;
            }
            return None;
        } else {
            break;
        }
    }
    let module_name = module_name?;

    let sorted_code = sort_import_item_list(code_part);
    let normalized_line = match comment_part {
        Some(c) => format!("{}  {}", sorted_code, c),
        None => sorted_code,
    };
    Some((module_name, qualified, normalized_line))
}

fn sort_import_item_list(code_part: &str) -> String {
    let Some(open_idx) = code_part.find('(') else {
        return code_part.to_string();
    };
    let Some(close_idx) = code_part.rfind(')') else {
        return code_part.to_string();
    };
    if open_idx >= close_idx {
        return code_part.to_string();
    }
    let inner = &code_part[open_idx + 1..close_idx];
    if inner.contains('(') || inner.contains(')') {
        return code_part.to_string();
    }
    let mut items: Vec<String> = inner
        .split(',')
        .map(|s| s.trim().to_string())
        .filter(|s| !s.is_empty())
        .collect();
    // Preserve exact item count (do not dedup) so token preservation stays intact
    items.sort();
    format!(
        "{}({}){}",
        &code_part[..open_idx],
        items.join(", "),
        &code_part[close_idx + 1..]
    )
}

fn is_stdlib_module(module_name: &str) -> bool {
    matches!(
        module_name.split('.').next().unwrap_or(""),
        "Prelude" | "Control" | "Data" | "Debug" | "Foreign" | "GHC" | "Numeric" | "System" | "Text"
    )
}

fn is_indented_continuation(line: &str) -> bool {
    !line.trim().is_empty() && (line.starts_with(' ') || line.starts_with('\t'))
}

fn sortable_import_at(lines: &[String], idx: usize) -> Option<(String, bool, String)> {
    if lines
        .get(idx + 1)
        .map(|next| is_indented_continuation(next))
        .unwrap_or(false)
    {
        return None;
    }
    extract_import_info(&lines[idx])
}

fn sort_import_blocks(lines: &mut Vec<String>, group_imports: bool) {
    let mut i = 0;
    while i < lines.len() {
        if sortable_import_at(lines, i).is_some() {
            let start = i;
            while i < lines.len() && sortable_import_at(lines, i).is_some() {
                i += 1;
            }
            let mut entries: Vec<(String, bool, String)> = (start..i)
                .filter_map(|idx| sortable_import_at(lines, idx))
                .collect();
            entries.sort_by(|a, b| {
                a.0.cmp(&b.0)
                    .then_with(|| a.1.cmp(&b.1))
                    .then_with(|| a.2.cmp(&b.2))
            });

            if group_imports {
                let mut stdlib: Vec<String> = Vec::new();
                let mut third_party: Vec<String> = Vec::new();
                for (m, _, line) in entries {
                    if is_stdlib_module(&m) {
                        stdlib.push(line);
                    } else {
                        third_party.push(line);
                    }
                }
                let mut replacement = Vec::new();
                if !stdlib.is_empty() && !third_party.is_empty() {
                    replacement.extend(stdlib);
                    replacement.push(String::new());
                    replacement.extend(third_party);
                } else {
                    replacement.extend(stdlib);
                    replacement.extend(third_party);
                }
                let rep_len = replacement.len();
                lines.splice(start..i, replacement);
                i = start + rep_len;
            } else {
                for (idx, (_, _, line)) in entries.into_iter().enumerate() {
                    lines[start + idx] = line;
                }
            }
        } else {
            i += 1;
        }
    }
}

/// Unified diff with three lines of context, usable with `patch`.
pub fn format_diff(path: &str, original: &str, formatted: &str) -> String {
    const CONTEXT: usize = 3;
    if original == formatted {
        return String::new();
    }
    let a: Vec<&str> = original.split_inclusive('\n').collect();
    let b: Vec<&str> = formatted.split_inclusive('\n').collect();
    let edits = diff_lines(&a, &b);

    let mut out = format!("--- {}\n+++ {} (formatted)\n", path, path);
    let changes: Vec<usize> = (0..edits.len()).filter(|&i| edits[i].0 != ' ').collect();
    let mut next = 0usize;
    while next < changes.len() {
        let first = changes[next];
        let mut last = first;
        while next < changes.len() && changes[next] <= last + 2 * CONTEXT + 1 {
            last = changes[next];
            next += 1;
        }
        let hunk = first.saturating_sub(CONTEXT)..(last + CONTEXT + 1).min(edits.len());

        let count = |range: &[(char, &str)], skip: char| {
            range.iter().filter(|(tag, _)| *tag != skip).count()
        };
        let header = |before: usize, len: usize| {
            // An empty range names the line before it
            format!("{},{}", if len == 0 { before } else { before + 1 }, len)
        };
        let (head, body) = (&edits[..hunk.start], &edits[hunk]);
        out.push_str(&format!(
            "@@ -{} +{} @@\n",
            header(count(head, '+'), count(body, '+')),
            header(count(head, '-'), count(body, '-')),
        ));
        for (tag, line) in body {
            out.push(*tag);
            out.push_str(line);
            if !line.ends_with('\n') {
                out.push_str("\n\\ No newline at end of file\n");
            }
        }
    }
    out
}

/// Shortest edit script (Myers), as lines tagged ' ', '-' or '+'. Memory grows with the square
/// of the edit count, so beyond `MAX_EDITS` the differing region is replaced as a whole.
fn diff_lines<'a>(a: &[&'a str], b: &[&'a str]) -> Vec<(char, &'a str)> {
    const MAX_EDITS: isize = 2000;
    let prefix = a.iter().zip(b).take_while(|(x, y)| x == y).count();
    let (ra, rb) = (&a[prefix..], &b[prefix..]);
    let suffix = ra.iter().rev().zip(rb.iter().rev()).take_while(|(x, y)| x == y).count();
    let (ma, mb) = (&ra[..ra.len() - suffix], &rb[..rb.len() - suffix]);

    let (n, m) = (ma.len() as isize, mb.len() as isize);
    let offset = n + m + 1;
    let mut frontier = vec![0isize; (2 * offset + 1) as usize];
    // trace[d] holds the frontier entries for diagonals -d..=d before round d
    let mut trace: Vec<Vec<isize>> = Vec::new();
    let goes_down = |k: isize, d: isize, left: isize, right: isize| k == -d || (k != d && left < right);

    let mut found = false;
    'search: for d in 0..=(n + m).min(MAX_EDITS) {
        trace.push(frontier[(offset - d - 1) as usize..=(offset + d + 1) as usize].to_vec());
        for k in (-d..=d).step_by(2) {
            let at = (offset + k) as usize;
            let mut x = if goes_down(k, d, frontier[at - 1], frontier[at + 1]) {
                frontier[at + 1]
            } else {
                frontier[at - 1] + 1
            };
            while x < n && x - k < m && ma[x as usize] == mb[(x - k) as usize] {
                x += 1;
            }
            frontier[at] = x;
            if x >= n && x - k >= m {
                found = true;
                break 'search;
            }
        }
    }

    let mut middle = Vec::new();
    if !found {
        trace.clear();
        middle.extend(mb.iter().rev().map(|l| ('+', *l)));
        middle.extend(ma.iter().rev().map(|l| ('-', *l)));
    }
    let (mut x, mut y) = (n, m);
    for (d, row) in trace.iter().enumerate().rev() {
        let d = d as isize;
        let k = x - y;
        let at = |k: isize| row[(k + d + 1) as usize];
        let prev_k = if goes_down(k, d, at(k - 1), at(k + 1)) { k + 1 } else { k - 1 };
        let (prev_x, prev_y) = if d == 0 { (0, 0) } else { (at(prev_k), at(prev_k) - prev_k) };
        while x > prev_x && y > prev_y {
            x -= 1;
            y -= 1;
            middle.push((' ', ma[x as usize]));
        }
        if y > prev_y {
            y -= 1;
            middle.push(('+', mb[y as usize]));
        } else if x > prev_x {
            x -= 1;
            middle.push(('-', ma[x as usize]));
        }
    }
    middle.reverse();

    let mut out: Vec<(char, &str)> = a[..prefix].iter().map(|l| (' ', *l)).collect();
    out.extend(middle);
    out.extend(ra[ra.len() - suffix..].iter().map(|l| (' ', *l)));
    out
}
