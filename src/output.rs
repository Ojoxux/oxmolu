//! Output formatters for diagnostics: plain text, JSON, and SARIF v2.1.0.

use crate::config::OutputFormat;
use crate::linter::Diagnostic;

pub fn render_diagnostics(diags: &[Diagnostic], format: OutputFormat) -> String {
    match format {
        OutputFormat::Text => {
            let mut out = String::new();
            for d in diags {
                out.push_str(&format!("{}\n", d));
            }
            out
        }
        OutputFormat::Json => render_json(diags),
        OutputFormat::Sarif => render_sarif(diags),
    }
}

fn escape_json(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 8);
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 => out.push_str(&format!("\\u{:04x}", c as u32)),
            c => out.push(c),
        }
    }
    out
}

fn render_json(diags: &[Diagnostic]) -> String {
    let mut out = String::from("[\n");
    for (idx, d) in diags.iter().enumerate() {
        let file_json = match &d.file {
            Some(f) => format!("\"{}\"", escape_json(f)),
            None => "null".to_string(),
        };
        let sug_json = match &d.suggestion {
            Some(s) => format!("\"{}\"", escape_json(s)),
            None => "null".to_string(),
        };
        out.push_str(&format!(
            "  {{\n    \"file\": {},\n    \"line\": {},\n    \"col\": {},\n    \"severity\": \"{}\",\n    \"rule_id\": \"{}\",\n    \"rule_name\": \"{}\",\n    \"message\": \"{}\",\n    \"suggestion\": {},\n    \"fixable\": {}\n  }}",
            file_json,
            d.line,
            d.col,
            d.severity,
            d.rule_id,
            d.rule_name,
            escape_json(&d.message),
            sug_json,
            d.fix.is_some()
        ));
        if idx + 1 < diags.len() {
            out.push(',');
        }
        out.push('\n');
    }
    out.push_str("]\n");
    out
}

fn render_sarif(diags: &[Diagnostic]) -> String {
    let mut results = String::new();
    for (idx, d) in diags.iter().enumerate() {
        let uri = d.file.as_deref().unwrap_or("<stdin>");
        results.push_str(&format!(
            "        {{\n          \"ruleId\": \"{}\",\n          \"level\": \"{}\",\n          \"message\": {{ \"text\": \"{}\" }},\n          \"locations\": [\n            {{\n              \"physicalLocation\": {{\n                \"artifactLocation\": {{ \"uri\": \"{}\" }},\n                \"region\": {{ \"startLine\": {}, \"startColumn\": {}, \"endLine\": {}, \"endColumn\": {} }}\n              }}\n            }}\n          ]\n        }}",
            d.rule_id,
            d.severity.as_sarif_level(),
            escape_json(&d.message),
            escape_json(uri),
            d.line,
            d.col,
            d.end_line,
            d.end_col
        ));
        if idx + 1 < diags.len() {
            results.push(',');
        }
        results.push('\n');
    }

    format!(
        "{{\n  \"version\": \"2.1.0\",\n  \"$schema\": \"https://json.schemastore.org/sarif-2.1.0.json\",\n  \"runs\": [\n    {{\n      \"tool\": {{\n        \"driver\": {{\n          \"name\": \"oxmolu\",\n          \"version\": \"{}\"\n        }}\n      }},\n      \"results\": [\n{}\n      ]\n    }}\n  ]\n}}\n",
        env!("CARGO_PKG_VERSION"),
        results.trim_end_matches('\n')
    )
}
