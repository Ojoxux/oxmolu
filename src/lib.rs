pub mod ast;
pub mod config;
pub mod formatter;
pub mod layout;
pub mod lexer;
pub mod linter;
pub mod output;
pub mod parser;
pub mod pragma;

pub use config::{Config, FormatStyle, OutputFormat};
pub use formatter::{format_diff, format_source};
pub use linter::{apply_fixes, fix_source, lint_source, Diagnostic, Fix, Severity};
pub use output::render_diagnostics;
