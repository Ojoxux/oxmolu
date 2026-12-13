//! GHC LANGUAGE pragmas and HLint ignore annotation/comment parser.

use std::collections::{HashMap, HashSet};

use crate::lexer::{Token, TokenKind};

#[derive(Debug, Clone, Default)]
pub struct LanguageExtensions {
    pub enabled: HashSet<String>,
}

impl LanguageExtensions {
    pub fn from_tokens(tokens: &[Token]) -> Self {
        let mut enabled = HashSet::new();
        for tok in tokens {
            if tok.kind != TokenKind::Pragma {
                continue;
            }
            let inner = tok
                .text
                .trim_start_matches("{-#")
                .trim_end_matches("#-}")
                .trim();
            // Case-insensitive check for LANGUAGE pragma
            if inner.len() >= 8 && inner[..8].eq_ignore_ascii_case("LANGUAGE") {
                let list = inner[8..].trim();
                for ext in list.split(',') {
                    let name = ext.trim();
                    if !name.is_empty() {
                        enabled.insert(name.to_string());
                    }
                }
            }
        }
        Self { enabled }
    }

    pub fn has(&self, ext: &str) -> bool {
        self.enabled.contains(ext)
    }
}

/// HLint-compatible ignore directives parsed from `{- HLINT ignore ... -}`
/// and `{-# ANN ... "HLint: ignore ..." #-}`.
#[derive(Debug, Clone, Default)]
pub struct IgnoreDirectives {
    /// Rules ignored for the entire module (empty string = ignore all rules).
    pub module_ignores: HashSet<String>,
    /// Rules ignored per binding/function name.
    pub decl_ignores: HashMap<String, HashSet<String>>,
}

impl IgnoreDirectives {
    pub fn from_tokens(tokens: &[Token]) -> Self {
        let mut res = Self::default();
        for tok in tokens {
            match tok.kind {
                TokenKind::BlockComment => {
                    let inner = tok
                        .text
                        .trim_start_matches("{-")
                        .trim_end_matches("-}")
                        .trim();
                    if let Some(rest) = inner.strip_prefix("HLINT") {
                        let rest = rest.trim();
                        if let Some(after_ignore) = rest.strip_prefix("ignore") {
                            res.parse_hlint_ignore_body(after_ignore.trim());
                        }
                    }
                }
                TokenKind::Pragma => {
                    let inner = tok
                        .text
                        .trim_start_matches("{-#")
                        .trim_end_matches("#-}")
                        .trim();
                    if inner.len() >= 3 && inner[..3].eq_ignore_ascii_case("ANN") {
                        if let Some(idx) = inner.find("HLint: ignore") {
                            let target_part = inner[3..idx].trim();
                            let target_name = target_part
                                .trim_end_matches('"')
                                .trim()
                                .split_whitespace()
                                .next()
                                .unwrap_or("module")
                                .trim_matches('"');
                            let after_prefix = &inner[idx + "HLint: ignore".len()..];
                            let rule_part = after_prefix
                                .split('"')
                                .next()
                                .unwrap_or("")
                                .trim();
                            if target_name == "module" {
                                res.module_ignores.insert(normalize_rule_key(rule_part));
                            } else {
                                res.decl_ignores
                                    .entry(target_name.to_string())
                                    .or_default()
                                    .insert(normalize_rule_key(rule_part));
                            }
                        }
                    }
                }
                _ => {}
            }
        }
        res
    }

    fn parse_hlint_ignore_body(&mut self, body: &str) {
        // Formats supported:
        //   "Eta reduce"
        //   foo "Eta reduce"
        //   "module" "Use null"
        let quotes = extract_quoted_strings(body);
        if quotes.is_empty() {
            // `{- HLINT ignore -}` -> ignore all in module
            self.module_ignores.insert(String::new());
            return;
        }
        let before_first_quote = body
            .split('"')
            .next()
            .unwrap_or("")
            .trim();
        if !before_first_quote.is_empty() && before_first_quote != "module" {
            self.decl_ignores
                .entry(before_first_quote.to_string())
                .or_default()
                .insert(normalize_rule_key(&quotes[0]));
        } else if quotes.len() >= 2 && quotes[0] != "module" {
            self.decl_ignores
                .entry(quotes[0].clone())
                .or_default()
                .insert(normalize_rule_key(&quotes[1]));
        } else {
            let rule = quotes.last().unwrap();
            self.module_ignores.insert(normalize_rule_key(rule));
        }
    }

    pub fn is_ignored(
        &self,
        decl_name: Option<&str>,
        rule_id: &str,
        rule_name: &str,
        hlint_alias: &str,
    ) -> bool {
        if self.module_ignores.contains("")
            || self.module_ignores.contains(&normalize_rule_key(rule_id))
            || self.module_ignores.contains(&normalize_rule_key(rule_name))
            || self.module_ignores.contains(&normalize_rule_key(hlint_alias))
        {
            return true;
        }
        if let Some(name) = decl_name {
            if let Some(set) = self.decl_ignores.get(name) {
                if set.contains("")
                    || set.contains(&normalize_rule_key(rule_id))
                    || set.contains(&normalize_rule_key(rule_name))
                    || set.contains(&normalize_rule_key(hlint_alias))
                {
                    return true;
                }
            }
        }
        false
    }
}

pub fn normalize_rule_key(s: &str) -> String {
    s.trim().to_ascii_lowercase().replace(['-', '_'], " ")
}

fn extract_quoted_strings(s: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut in_q = false;
    let mut cur = String::new();
    for ch in s.chars() {
        if ch == '"' {
            if in_q {
                out.push(cur.clone());
                cur.clear();
                in_q = false;
            } else {
                in_q = true;
            }
        } else if in_q {
            cur.push(ch);
        }
    }
    out
}
