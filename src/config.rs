use std::collections::HashSet;
use std::fs;
use std::path::{Path, PathBuf};

use crate::pragma::normalize_rule_key;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OutputFormat {
    Text,
    Json,
    Sarif,
}

impl OutputFormat {
    pub fn parse(s: &str) -> Result<Self, String> {
        match s.to_ascii_lowercase().as_str() {
            "text" => Ok(OutputFormat::Text),
            "json" => Ok(OutputFormat::Json),
            "sarif" => Ok(OutputFormat::Sarif),
            _ => Err(format!(
                "unknown output format `{}` (expected: text, json, sarif)",
                s
            )),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FormatStyle {
    Ormolu,
    Fourmolu,
}

impl FormatStyle {
    pub fn parse(s: &str) -> Result<Self, String> {
        match s.to_ascii_lowercase().as_str() {
            "ormolu" => Ok(FormatStyle::Ormolu),
            "fourmolu" => Ok(FormatStyle::Fourmolu),
            _ => Err(format!("unknown style `{}` (expected: ormolu, fourmolu)", s)),
        }
    }
}

/// Configuration for oxmolu, loadable from `.oxmolu.toml` or CLI flags.
#[derive(Debug, Clone)]
pub struct Config {
    pub style: FormatStyle,
    pub indent_width: usize,
    pub max_line_length: usize,
    pub sort_imports: bool,
    pub group_imports: bool,
    pub trim_trailing_whitespace: bool,
    pub ensure_final_newline: bool,
    pub max_blank_lines: usize,
    pub disabled_rules: HashSet<String>,
    pub output_format: OutputFormat,
}

impl Default for Config {
    fn default() -> Self {
        Self::from_style(FormatStyle::Ormolu)
    }
}

impl Config {
    pub fn from_style(style: FormatStyle) -> Self {
        let indent_width = match style {
            FormatStyle::Ormolu => 2,
            FormatStyle::Fourmolu => 4,
        };
        Self {
            style,
            indent_width,
            max_line_length: 100,
            sort_imports: true,
            group_imports: true,
            trim_trailing_whitespace: true,
            ensure_final_newline: true,
            max_blank_lines: 2,
            disabled_rules: HashSet::new(),
            output_format: OutputFormat::Text,
        }
    }

    pub fn is_rule_enabled(&self, rule_id: &str) -> bool {
        !self.disabled_rules.contains(&normalize_rule_key(rule_id))
    }

    pub fn is_rule_enabled_with_aliases(&self, rule_id: &str, rule_name: &str, hlint_alias: &str) -> bool {
        !self.disabled_rules.contains(&normalize_rule_key(rule_id))
            && !self.disabled_rules.contains(&normalize_rule_key(rule_name))
            && !self.disabled_rules.contains(&normalize_rule_key(hlint_alias))
    }

    pub fn disable_rule(&mut self, rule: &str) {
        self.disabled_rules.insert(normalize_rule_key(rule));
    }

    pub fn default_toml() -> &'static str {
        r#"# oxmolu configuration

[format]
# Preset style: "ormolu" (2-space indent) or "fourmolu" (4-space indent)
style = "ormolu"
indent_width = 2
max_line_length = 100
sort_imports = true
group_imports = true
trim_trailing_whitespace = true
ensure_final_newline = true
max_blank_lines = 2

[lint]
# Rule IDs or HLint names to disable, e.g. ["HS006", "Eta reduce"]
disabled_rules = []
"#
    }

    pub fn discover_and_load(start_dir: &Path) -> Result<(Self, Option<PathBuf>), String> {
        let mut cur = Some(start_dir);
        while let Some(dir) = cur {
            let candidate = dir.join(".oxmolu.toml");
            if candidate.is_file() {
                let content = fs::read_to_string(&candidate)
                    .map_err(|e| format!("failed to read {}: {}", candidate.display(), e))?;
                let cfg = Self::from_toml_str(&content)?;
                return Ok((cfg, Some(candidate)));
            }
            cur = dir.parent();
        }
        Ok((Self::default(), None))
    }

    pub fn from_toml_str(input: &str) -> Result<Self, String> {
        let mut cfg = Self::default();
        let mut section = String::new();
        let mut explicit_indent = false;

        let lines: Vec<&str> = input.lines().collect();
        let mut idx = 0usize;
        while idx < lines.len() {
            let line_no = idx + 1;
            let line = strip_toml_comment(lines[idx]).trim();
            idx += 1;
            if line.is_empty() {
                continue;
            }
            if line.starts_with('[') && line.ends_with(']') {
                section = line[1..line.len() - 1].trim().to_string();
                continue;
            }
            let Some((key_raw, val_raw)) = line.split_once('=') else {
                return Err(format!("config line {}: expected `key = value`", line_no));
            };
            let key = key_raw.trim();
            let mut val_owned = val_raw.trim().to_string();
            if val_owned.starts_with('[') && !val_owned.ends_with(']') {
                while idx < lines.len() {
                    let cont = strip_toml_comment(lines[idx]).trim();
                    idx += 1;
                    if !cont.is_empty() {
                        val_owned.push(' ');
                        val_owned.push_str(cont);
                        if cont.ends_with(']') {
                            break;
                        }
                    }
                }
            }
            let val = val_owned.as_str();

            match (section.as_str(), key) {
                ("format", "style") | ("", "style") => {
                    let s = val.trim_matches(|c| c == '"' || c == '\'');
                    let st = FormatStyle::parse(s)?;
                    cfg.style = st;
                    if !explicit_indent {
                        cfg.indent_width = match st {
                            FormatStyle::Ormolu => 2,
                            FormatStyle::Fourmolu => 4,
                        };
                    }
                }
                ("format", "indent_width") | ("", "indent_width") => {
                    cfg.indent_width = parse_usize(val, line_no)?;
                    explicit_indent = true;
                }
                ("format", "max_line_length") | ("", "max_line_length") => {
                    cfg.max_line_length = parse_usize(val, line_no)?;
                }
                ("format", "sort_imports") | ("", "sort_imports") => {
                    cfg.sort_imports = parse_bool(val, line_no)?;
                }
                ("format", "group_imports") | ("", "group_imports") => {
                    cfg.group_imports = parse_bool(val, line_no)?;
                }
                ("format", "trim_trailing_whitespace") | ("", "trim_trailing_whitespace") => {
                    cfg.trim_trailing_whitespace = parse_bool(val, line_no)?;
                }
                ("format", "ensure_final_newline") | ("", "ensure_final_newline") => {
                    cfg.ensure_final_newline = parse_bool(val, line_no)?;
                }
                ("format", "max_blank_lines") | ("", "max_blank_lines") => {
                    cfg.max_blank_lines = parse_usize(val, line_no)?;
                }
                ("lint", "disabled_rules") | ("", "disabled_rules") => {
                    for item in parse_string_array(val, line_no)? {
                        cfg.disable_rule(&item);
                    }
                }
                _ => {
                    return Err(format!(
                        "config line {}: unknown key `{}` in section `[{}]`",
                        line_no, key, section
                    ));
                }
            }
        }

        Ok(cfg)
    }
}

fn strip_toml_comment(line: &str) -> &str {
    let mut quote: Option<char> = None;
    let mut escaped = false;
    for (i, ch) in line.char_indices() {
        if escaped {
            escaped = false;
            continue;
        }
        if ch == '\\' && quote == Some('"') {
            escaped = true;
            continue;
        }
        if let Some(q) = quote {
            if ch == q {
                quote = None;
            }
            continue;
        }
        if ch == '"' || ch == '\'' {
            quote = Some(ch);
            continue;
        }
        if ch == '#' {
            return &line[..i];
        }
    }
    line
}

fn parse_usize(val: &str, line_no: usize) -> Result<usize, String> {
    val.parse::<usize>()
        .map_err(|_| format!("config line {}: expected integer, got `{}`", line_no, val))
}

fn parse_bool(val: &str, line_no: usize) -> Result<bool, String> {
    match val {
        "true" => Ok(true),
        "false" => Ok(false),
        _ => Err(format!("config line {}: expected boolean, got `{}`", line_no, val)),
    }
}

fn parse_string_array(val: &str, line_no: usize) -> Result<Vec<String>, String> {
    let trimmed = val.trim();
    if !trimmed.starts_with('[') || !trimmed.ends_with(']') {
        return Err(format!("config line {}: expected array `[...]`", line_no));
    }
    let inner = trimmed[1..trimmed.len() - 1].trim();
    if inner.is_empty() {
        return Ok(Vec::new());
    }
    let mut out = Vec::new();
    for part in inner.split(',') {
        let p = part.trim();
        if p.is_empty() {
            continue;
        }
        if (p.starts_with('"') && p.ends_with('"') && p.len() >= 2)
            || (p.starts_with('\'') && p.ends_with('\'') && p.len() >= 2)
        {
            out.push(p[1..p.len() - 1].to_string());
        } else {
            return Err(format!(
                "config line {}: expected quoted string in array, got `{}`",
                line_no, p
            ));
        }
    }
    Ok(out)
}
