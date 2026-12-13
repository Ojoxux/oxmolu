use std::env;
use std::fs;
use std::io::{self, Read};
use std::path::{Path, PathBuf};
use std::process;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::thread;
use std::time::Instant;

use oxmolu::{
    fix_source, format_diff, format_source, lint_source, render_diagnostics, Config, Diagnostic,
    FormatStyle, OutputFormat, Severity,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Mode {
    Check,
    Lint,
    Fmt,
    Init,
}

struct CliArgs {
    mode: Mode,
    write: bool,
    fix: bool,
    diff: bool,
    stdin: bool,
    timings: bool,
    config_path: Option<PathBuf>,
    style_override: Option<FormatStyle>,
    indent_override: Option<usize>,
    max_len_override: Option<usize>,
    no_sort_imports: bool,
    no_group_imports: bool,
    disabled_rules: Vec<String>,
    output_format: OutputFormat,
    paths: Vec<PathBuf>,
}

fn print_help() {
    println!(
        "\
oxmolu {} — GHC-compatible Haskell linter, auto-fixer, and formatter in Rust

USAGE:
    oxmolu <COMMAND> [OPTIONS] [PATH...]

COMMANDS:
    check       Run linter and format check (default)
    lint        Run linter diagnostics (supports --fix)
    fmt         Format Haskell files (prints to stdout unless --write is set)
    init        Generate a default .oxmolu.toml in the current directory

OPTIONS:
    -w, --write              Write formatted output back to files (for `fmt`)
    --fix                    Apply safe auto-fixes (for `lint` and `check`)
    -d, --diff               Show diff when formatting changes are needed
    --stdin                  Read Haskell source from standard input
    --timings                Print elapsed processing time and throughput
    -c, --config <PATH>      Path to .oxmolu.toml
    --style <STYLE>          Formatting preset: ormolu (2-space) or fourmolu (4-space)
    --format <FMT>           Diagnostic output format: text, json, sarif (default: text)
    --indent <N>             Spaces per tab/indent level (default: 2)
    --max-line-length <N>    Max line length for wrapping & HS009 (default: 100)
    --no-sort-imports        Disable alphabetical sorting of import blocks
    --no-group-imports       Disable blank-line grouping of stdlib vs project imports
    --disable <RULE>         Disable rule by ID or HLint name (e.g. --disable \"Eta reduce\")
    -h, --help               Show this help message
    -V, --version            Show version
",
        env!("CARGO_PKG_VERSION")
    );
}

fn parse_args() -> Result<CliArgs, String> {
    let mut args = env::args().skip(1).peekable();
    let mut mode = Mode::Check;
    let mut write = false;
    let mut fix = false;
    let mut diff = false;
    let mut stdin = false;
    let mut timings = false;
    let mut config_path = None;
    let mut style_override = None;
    let mut indent_override = None;
    let mut max_len_override = None;
    let mut no_sort_imports = false;
    let mut no_group_imports = false;
    let mut disabled_rules = Vec::new();
    let mut output_format = OutputFormat::Text;
    let mut paths = Vec::new();

    if let Some(first) = args.peek() {
        match first.as_str() {
            "check" => {
                mode = Mode::Check;
                args.next();
            }
            "lint" => {
                mode = Mode::Lint;
                args.next();
            }
            "fmt" => {
                mode = Mode::Fmt;
                args.next();
            }
            "init" => {
                mode = Mode::Init;
                args.next();
            }
            "-h" | "--help" => {
                print_help();
                process::exit(0);
            }
            "-V" | "--version" => {
                println!("oxmolu {}", env!("CARGO_PKG_VERSION"));
                process::exit(0);
            }
            _ => {}
        }
    }

    while let Some(arg) = args.next() {
        match arg.as_str() {
            "-h" | "--help" => {
                print_help();
                process::exit(0);
            }
            "-V" | "--version" => {
                println!("oxmolu {}", env!("CARGO_PKG_VERSION"));
                process::exit(0);
            }
            "-w" | "--write" => write = true,
            "--fix" => fix = true,
            "-d" | "--diff" => diff = true,
            "--stdin" => stdin = true,
            "--timings" => timings = true,
            "--no-sort-imports" => no_sort_imports = true,
            "--no-group-imports" => no_group_imports = true,
            "-c" | "--config" => {
                let val = args
                    .next()
                    .ok_or_else(|| "--config requires a file path".to_string())?;
                config_path = Some(PathBuf::from(val));
            }
            "--style" => {
                let val = args
                    .next()
                    .ok_or_else(|| "--style requires ormolu or fourmolu".to_string())?;
                style_override = Some(FormatStyle::parse(&val)?);
            }
            "--format" => {
                let val = args
                    .next()
                    .ok_or_else(|| "--format requires text, json, or sarif".to_string())?;
                output_format = OutputFormat::parse(&val)?;
            }
            "--indent" => {
                let val = args
                    .next()
                    .ok_or_else(|| "--indent requires a number".to_string())?;
                indent_override = Some(
                    val.parse::<usize>()
                        .map_err(|_| format!("invalid --indent value: {}", val))?,
                );
            }
            "--max-line-length" => {
                let val = args
                    .next()
                    .ok_or_else(|| "--max-line-length requires a number".to_string())?;
                max_len_override = Some(
                    val.parse::<usize>()
                        .map_err(|_| format!("invalid --max-line-length value: {}", val))?,
                );
            }
            "--disable" => {
                let rule = args
                    .next()
                    .ok_or_else(|| "--disable requires a rule ID or HLint name".to_string())?;
                disabled_rules.push(rule);
            }
            other if other.starts_with('-') => {
                return Err(format!("unknown option: {}", other));
            }
            path => paths.push(PathBuf::from(path)),
        }
    }

    if mode != Mode::Init && !stdin && paths.is_empty() {
        return Err("no input files provided (use --stdin or pass file/directory paths)".into());
    }

    Ok(CliArgs {
        mode,
        write,
        fix,
        diff,
        stdin,
        timings,
        config_path,
        style_override,
        indent_override,
        max_len_override,
        no_sort_imports,
        no_group_imports,
        disabled_rules,
        output_format,
        paths,
    })
}

fn build_config(cli: &CliArgs) -> Result<Config, String> {
    let mut cfg = if let Some(ref p) = cli.config_path {
        let content = fs::read_to_string(p)
            .map_err(|e| format!("failed to read config {}: {}", p.display(), e))?;
        Config::from_toml_str(&content)?
    } else {
        let cwd = env::current_dir().unwrap_or_else(|_| PathBuf::from("."));
        let (loaded, _) = Config::discover_and_load(&cwd)?;
        loaded
    };

    if let Some(style) = cli.style_override {
        cfg.style = style;
        cfg.indent_width = match style {
            FormatStyle::Ormolu => 2,
            FormatStyle::Fourmolu => 4,
        };
    }
    if let Some(w) = cli.indent_override {
        cfg.indent_width = w;
    }
    if let Some(m) = cli.max_len_override {
        cfg.max_line_length = m;
    }
    if cli.no_sort_imports {
        cfg.sort_imports = false;
    }
    if cli.no_group_imports {
        cfg.group_imports = false;
    }
    for r in &cli.disabled_rules {
        cfg.disable_rule(r);
    }
    cfg.output_format = cli.output_format;
    Ok(cfg)
}

fn collect_hs_files(paths: &[PathBuf]) -> io::Result<Vec<PathBuf>> {
    let mut files = Vec::new();
    for path in paths {
        if path.is_dir() {
            collect_recursive(path, &mut files)?;
        } else {
            files.push(path.clone());
        }
    }
    files.sort();
    files.dedup();
    Ok(files)
}

fn collect_recursive(path: &Path, out: &mut Vec<PathBuf>) -> io::Result<()> {
    if path.is_dir() {
        for entry in fs::read_dir(path)? {
            let entry = entry?;
            if entry.file_type()?.is_symlink() {
                continue;
            }
            let child = entry.path();
            let name = child.file_name().and_then(|s| s.to_str()).unwrap_or("");
            if name.starts_with('.') || name == "dist-newstyle" || name == ".stack-work" {
                continue;
            }
            collect_recursive(&child, out)?;
        }
    } else if path.is_file()
        && path.extension().and_then(|e| e.to_str()) == Some("hs")
    {
        out.push(path.to_path_buf());
    }
    Ok(())
}

struct FileOutcome {
    diags: Vec<Diagnostic>,
    stdout_text: String,
    stderr_text: String,
    bytes: usize,
    lines: usize,
    had_format_diff: bool,
    io_error: bool,
}

fn process_file(
    display_path: &str,
    real_path: Option<&Path>,
    source: &str,
    cli: &CliArgs,
    config: &Config,
) -> FileOutcome {
    let mut current = source.to_string();
    let mut stdout_text = String::new();
    let mut stderr_text = String::new();
    let mut had_format_diff = false;
    let bytes = source.len();
    let lines = source.lines().count();

    let mut diags = if matches!(cli.mode, Mode::Lint | Mode::Check) {
        lint_source(&current, Some(display_path), config)
    } else {
        Vec::new()
    };

    if cli.fix && !diags.is_empty() {
        let (fixed, count, remaining) = fix_source(&current, Some(display_path), config);
        if count > 0 {
            current = fixed;
            if let Some(p) = real_path {
                if let Err(err) = fs::write(p, &current) {
                    stderr_text.push_str(&format!("error writing {}: {}\n", display_path, err));
                    return FileOutcome {
                        diags,
                        stdout_text,
                        stderr_text,
                        bytes,
                        lines,
                        had_format_diff,
                        io_error: true,
                    };
                }
                stderr_text.push_str(&format!("fixed {} issue(s) in {}\n", count, display_path));
            }
            diags = remaining;
        }
    }

    if cli.mode == Mode::Lint && cli.fix && real_path.is_none() && config.output_format == OutputFormat::Text {
        stdout_text.push_str(&current);
    }

    if matches!(cli.mode, Mode::Fmt | Mode::Check) {
        let formatted = format_source(&current, config);
        match cli.mode {
            Mode::Fmt => {
                if cli.diff {
                    let d = format_diff(display_path, &current, &formatted);
                    if !d.is_empty() {
                        stdout_text.push_str(&d);
                    }
                } else if cli.write {
                    if let Some(path) = real_path {
                        if current != formatted {
                            if let Err(err) = fs::write(path, &formatted) {
                                stderr_text.push_str(&format!(
                                    "error writing {}: {}\n",
                                    display_path, err
                                ));
                                return FileOutcome {
                                    diags,
                                    stdout_text,
                                    stderr_text,
                                    bytes,
                                    lines,
                                    had_format_diff,
                                    io_error: true,
                                };
                            }
                            stderr_text.push_str(&format!("formatted: {}\n", display_path));
                        }
                    } else {
                        stdout_text.push_str(&formatted);
                    }
                } else {
                    stdout_text.push_str(&formatted);
                }
            }
            Mode::Check => {
                if cli.fix {
                    if let Some(path) = real_path {
                        if current != formatted {
                            if let Err(err) = fs::write(path, &formatted) {
                                stderr_text.push_str(&format!(
                                    "error writing {}: {}\n",
                                    display_path, err
                                ));
                                return FileOutcome {
                                    diags,
                                    stdout_text,
                                    stderr_text,
                                    bytes,
                                    lines,
                                    had_format_diff,
                                    io_error: true,
                                };
                            }
                            stderr_text.push_str(&format!("formatted: {}\n", display_path));
                        }
                    } else if config.output_format == OutputFormat::Text {
                        stdout_text.push_str(&formatted);
                    }
                } else if current != formatted {
                    had_format_diff = true;
                    if cli.diff && config.output_format == OutputFormat::Text {
                        stdout_text.push_str(&format_diff(display_path, &current, &formatted));
                    } else if config.output_format == OutputFormat::Text {
                        stdout_text.push_str(&format!(
                            "{}: formatting differs (run `oxmolu fmt -w`)\n",
                            display_path
                        ));
                    } else {
                        diags.push(Diagnostic {
                            file: Some(display_path.to_string()),
                            line: 1,
                            col: 1,
                            end_line: 1,
                            end_col: 1,
                            severity: Severity::Warning,
                            rule_id: "HS000",
                            rule_name: "formatting-differs",
                            message: "File formatting differs from configured style."
                                .to_string(),
                            suggestion: Some("Run `oxmolu fmt -w`.".to_string()),
                            fix: None,
                        });
                    }
                }
            }
            Mode::Lint | Mode::Init => {}
        }
    }

    FileOutcome {
        diags,
        stdout_text,
        stderr_text,
        bytes,
        lines,
        had_format_diff,
        io_error: false,
    }
}

fn process_path(file: &Path, cli: &CliArgs, config: &Config) -> FileOutcome {
    let display = file.display().to_string();
    match fs::read_to_string(file) {
        Ok(content) => process_file(&display, Some(file), &content, cli, config),
        Err(err) => FileOutcome {
            diags: Vec::new(),
            stdout_text: String::new(),
            stderr_text: format!("error reading {}: {}\n", display, err),
            bytes: 0,
            lines: 0,
            had_format_diff: false,
            io_error: true,
        },
    }
}

fn main() {
    let started = Instant::now();
    let cli = match parse_args() {
        Ok(c) => c,
        Err(err) => {
            eprintln!("error: {}\nRun `oxmolu --help` for usage.", err);
            process::exit(2);
        }
    };

    if cli.mode == Mode::Init {
        let target = Path::new(".oxmolu.toml");
        if target.exists() {
            eprintln!("error: .oxmolu.toml already exists");
            process::exit(2);
        }
        if let Err(err) = fs::write(target, Config::default_toml()) {
            eprintln!("error writing .oxmolu.toml: {}", err);
            process::exit(2);
        }
        println!("Created .oxmolu.toml");
        process::exit(0);
    }

    let config = match build_config(&cli) {
        Ok(c) => c,
        Err(err) => {
            eprintln!("config error: {}", err);
            process::exit(2);
        }
    };

    if cli.stdin {
        let mut buf = String::new();
        if let Err(err) = io::stdin().read_to_string(&mut buf) {
            eprintln!("error reading stdin: {}", err);
            process::exit(2);
        }
        let outcome = process_file("<stdin>", None, &buf, &cli, &config);
        if cli.mode != Mode::Fmt {
            let rendered = render_diagnostics(&outcome.diags, config.output_format);
            if cli.fix && config.output_format == OutputFormat::Text {
                eprint!("{}", rendered);
            } else {
                print!("{}", rendered);
            }
        }
        print!("{}", outcome.stdout_text);
        eprint!("{}", outcome.stderr_text);
        if cli.timings {
            let secs = started.elapsed().as_secs_f64();
            eprintln!(
                "[timings] 1 file, {} lines, {:.2} ms",
                outcome.lines,
                secs * 1000.0
            );
        }
        let code = if outcome.io_error {
            2
        } else if !outcome.diags.is_empty() || outcome.had_format_diff {
            1
        } else {
            0
        };
        process::exit(code);
    }

    let targets = match collect_hs_files(&cli.paths) {
        Ok(t) => t,
        Err(err) => {
            eprintln!("error scanning files: {}", err);
            process::exit(2);
        }
    };

    if targets.is_empty() {
        eprintln!("no .hs files found.");
        process::exit(0);
    }

    let file_count = targets.len();
    let workers = thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(1)
        .min(file_count);
    let next_file = AtomicUsize::new(0);
    let mut outcomes: Vec<(usize, FileOutcome)> = thread::scope(|s| {
        let handles: Vec<_> = (0..workers)
            .map(|_| {
                s.spawn(|| {
                    let mut done = Vec::new();
                    loop {
                        let idx = next_file.fetch_add(1, Ordering::Relaxed);
                        let Some(file) = targets.get(idx) else { break };
                        done.push((idx, process_path(file, &cli, &config)));
                    }
                    done
                })
            })
            .collect();

        handles.into_iter().flat_map(|h| h.join().unwrap()).collect()
    });
    outcomes.sort_by_key(|(idx, _)| *idx);

    let mut all_diags = Vec::new();
    let mut had_issues = false;
    let mut had_io_error = false;
    let mut total_bytes = 0usize;
    let mut total_lines = 0usize;

    for (_, o) in outcomes {
        if o.io_error {
            had_io_error = true;
        }
        if !o.diags.is_empty() || o.had_format_diff {
            had_issues = true;
        }
        total_bytes += o.bytes;
        total_lines += o.lines;
        all_diags.extend(o.diags);
        print!("{}", o.stdout_text);
        eprint!("{}", o.stderr_text);
    }

    if cli.mode != Mode::Fmt
        && (!all_diags.is_empty() || config.output_format != OutputFormat::Text)
    {
        print!("{}", render_diagnostics(&all_diags, config.output_format));
    }

    if cli.timings {
        let secs = started.elapsed().as_secs_f64().max(1e-9);
        let mb_per_s = (total_bytes as f64 / (1024.0 * 1024.0)) / secs;
        let lines_per_s = total_lines as f64 / secs;
        eprintln!(
            "[timings] {} file(s), {} lines, {:.2} ms ({:.0} lines/s, {:.2} MB/s)",
            file_count,
            total_lines,
            secs * 1000.0,
            lines_per_s,
            mb_per_s
        );
    }

    if had_io_error {
        process::exit(2);
    } else if had_issues {
        process::exit(1);
    } else {
        process::exit(0);
    }
}
