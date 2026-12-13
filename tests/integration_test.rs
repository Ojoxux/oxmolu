use oxmolu::layout::{resolve_layout, LayoutTokenKind};
use oxmolu::lexer::{tokenize, TokenKind};
use oxmolu::parser::parse_module;
use oxmolu::pragma::{IgnoreDirectives, LanguageExtensions};
use oxmolu::{
    apply_fixes, fix_source, format_diff, format_source, lint_source, render_diagnostics, Config, FormatStyle,
    OutputFormat,
};

#[test]
fn lexer_preserves_input_losslessly_and_tracks_byte_spans() {
    let src = "{-# LANGUAGE OverloadedStrings #-}\nmodule Main where\n\n-- line comment\n{- nested {- block -} comment -}\nmain :: IO ()\nmain = putStrLn \"hello \\\"world\\\"\"\n";
    let tokens = tokenize(src);
    let reconstructed: String = tokens.iter().map(|t| t.text.as_str()).collect();
    assert_eq!(reconstructed, src);
    assert_eq!(tokens[0].kind, TokenKind::Pragma);
    assert_eq!(&src[tokens[0].span.start..tokens[0].span.end], tokens[0].text);
}

#[test]
fn lexer_handles_ghc_extensions_losslessly() {
    let src = "\
{-# LANGUAGE CPP, QuasiQuotes, TemplateHaskell, TypeApplications, MagicHash, OverloadedLabels, UnboxedTuples, ImportQualifiedPost #-}
module GhcExt where
import Data.Map qualified as M
#ifdef DEBUG
debugFlag = True
#endif
sqlQuery = [sql| SELECT * FROM users WHERE id = 1 |]
thRef = ''Int
thVal = 'map
unboxed :: (# Int#, Int# #)
unboxed = (# 1#, 2# #)
typedApp = id @Int 42
labelVal = #userName
";
    let tokens = tokenize(src);
    let reconstructed: String = tokens.iter().map(|t| t.text.as_str()).collect();
    assert_eq!(reconstructed, src);
    assert!(tokens.iter().any(|t| t.kind == TokenKind::CppDirective));
    assert!(tokens.iter().any(|t| t.kind == TokenKind::QuasiQuote));
    assert!(tokens.iter().any(|t| t.kind == TokenKind::ThQuote));
    assert!(tokens.iter().any(|t| t.kind == TokenKind::Label));

    let exts = LanguageExtensions::from_tokens(&tokens);
    assert!(exts.has("QuasiQuotes"));
    assert!(exts.has("ImportQualifiedPost"));
}

#[test]
fn lexer_does_not_misclassify_col1_unboxed_close_or_spaceless_list_comp() {
    let src = "\
unboxed = (# 1
#)
#labelAtCol1 = 42
comp = [x|x<-[1..10]]
qq = [sql|SELECT 1|]
";
    let tokens = tokenize(src);
    assert!(!tokens.iter().any(|t| t.kind == TokenKind::CppDirective));
    let qq_count = tokens
        .iter()
        .filter(|t| t.kind == TokenKind::QuasiQuote)
        .count();
    assert_eq!(qq_count, 1, "only [sql|...|] should be a QuasiQuote");
}

#[test]
fn formatter_preserves_ghc_extensions_and_post_qualified_imports() {
    let src = "\
{-# LANGUAGE QuasiQuotes, TypeApplications, OverloadedLabels, ImportQualifiedPost #-}
module ExtFmt where

import MyApp.Core qualified as Core
import Data.Map qualified as M
import Data.List (sort, filter)  -- (note)

#ifdef UNIX
osName=\"unix\"
#endif

query = [sql|SELECT   *  FROM   t|]
val = id @Int 10
lbl = #email
bang !x = x
";
    let formatted = format_source(src, &Config::default());
    assert!(formatted.contains("[sql|SELECT   *  FROM   t|]"));
    assert!(formatted.contains("#ifdef UNIX"));
    assert!(formatted.contains("id @Int 10"));
    assert!(formatted.contains("#email"));
    assert!(formatted.contains("bang !x = x"));
    assert!(formatted.contains("import Data.List (filter, sort)  -- (note)"));
    assert!(formatted.contains("import Data.Map qualified as M\n\nimport MyApp.Core qualified as Core"));
}

#[test]
fn formatter_wraps_type_signatures_only_at_depth_zero() {
    let mut cfg = Config::default();
    cfg.max_line_length = 45;
    let src = "higherOrder :: (Int -> Bool) -> [Int] -> [Int]\n";
    let formatted = format_source(src, &cfg);
    // Must keep `(Int -> Bool)` intact on one piece rather than breaking inside parens
    assert!(formatted.contains("(Int -> Bool)"));
}

#[test]
fn linter_detects_issues_in_guards_where_clauses_and_nested_do() {
    let src = "\
module GuardWhere where

f :: [Int] -> Bool
f xs
  | length xs == 0 = True
  | otherwise = if null xs then True else False
  where
    helper ys = head ys

parenDo :: IO ()
parenDo = (do
  x <- getLine
  return x)
";
    let diags = lint_source(src, Some("GuardWhere.hs"), &Config::default());
    let ids: Vec<&str> = diags.iter().map(|d| d.rule_id).collect();
    assert!(ids.contains(&"HS002"), "expected HS002 in guard: {:?}", ids);
    assert!(ids.contains(&"HS001"), "expected HS001 in guard: {:?}", ids);
    assert!(ids.contains(&"HS006"), "expected HS006 in where: {:?}", ids);
    assert!(ids.contains(&"HS017"), "expected HS017 in paren do: {:?}", ids);
}

#[test]
fn linter_fixes_multiple_tabs_on_single_line() {
    let src = "f :: IO ()\nf = do\n\t\tputStrLn \"hi\"\n";
    let diags = lint_source(src, None, &Config::default());
    let (fixed, count) = apply_fixes(src, &diags);
    assert_eq!(count, 2);
    assert!(!fixed.contains('\t'));
    assert!(fixed.contains("    putStrLn"));
}

#[test]
fn linter_respects_hlint_ignore_directives() {
    let src = "\
module HLintCompat where

{- HLINT ignore foo \"Eta reduce\" -}
{-# ANN bar \"HLint: ignore Avoid partial\" #-}

foo :: [Int] -> [String]
foo = map (\\x -> show x)

bar :: [Int] -> Int
bar xs = head xs

baz :: [Int] -> Int
baz xs = head xs
";
    let diags = lint_source(src, Some("HLintCompat.hs"), &Config::default());
    assert!(!diags.iter().any(|d| d.rule_id == "HS005"));
    let hs006_lines: Vec<usize> = diags
        .iter()
        .filter(|d| d.rule_id == "HS006")
        .map(|d| d.line)
        .collect();
    assert_eq!(hs006_lines, vec![13]);

    let _ = IgnoreDirectives::from_tokens(&tokenize(src));
}

#[test]
fn layout_resolver_inserts_virtual_braces_and_semicolons() {
    let src = "module M where\nf x = do\n  a <- getLine\n  putStrLn a\ng = 1\n";
    let tokens = tokenize(src);
    let layout = resolve_layout(&tokens);
    let virtual_count = layout
        .iter()
        .filter(|t| {
            matches!(
                t.kind,
                LayoutTokenKind::VirtualOpenBrace
                    | LayoutTokenKind::VirtualCloseBrace
                    | LayoutTokenKind::VirtualSemicolon
            )
        })
        .count();
    assert!(
        virtual_count >= 4,
        "expected virtual layout tokens, got {}",
        virtual_count
    );
}

#[test]
fn parser_builds_module_ast_and_nested_tuples() {
    let src = "module Demo where\nimport Data.List (sort, nub)\nadd :: Int -> Int -> Int\nadd x y = x + y\ntup = (1, (2, 3))\n";
    let tokens = tokenize(src);
    let module = parse_module(&tokens);
    assert_eq!(module.name.as_deref(), Some("Demo"));
    assert_eq!(module.imports.len(), 1);
    assert_eq!(module.imports[0].module_name, "Data.List");
    assert_eq!(module.decls.len(), 3);
}

#[test]
fn linter_detects_all_core_and_ast_rules() {
    let src = "\
module Demo where

import Data.List
import Data.List

isEmpty xs = if length xs == 0 then True else False
invEmpty xs = if length xs == 0 then False else True
sameBranch c x = if c then x else x
redundantParen x = return (x)
doubleMap xs = map show (map negate xs)
etaTest = map (\\x -> show x) [1, 2, 3]
badPartial xs = head xs
notMember x xs = not (elem x xs)
notEq a b = not (a == b)
sumBad xs = foldl (+) 0 xs
flat xs = concat (map words xs)
anyBad xs = or (map null xs)
allBad xs = and (map null xs)
printBad x = putStrLn (show x)
legacyMap f xs = liftM f xs
redundantDo = do
  x <- getLine
  return x
";
    let cfg = Config::default();
    let diags = lint_source(src, Some("Demo.hs"), &cfg);
    let ids: Vec<&str> = diags.iter().map(|d| d.rule_id).collect();

    for expected in [
        "HS001", "HS002", "HS003", "HS004", "HS005", "HS006", "HS007", "HS011", "HS012", "HS013",
        "HS014", "HS015", "HS016", "HS017", "HS018", "HS019", "HS020",
    ] {
        assert!(ids.contains(&expected), "expected {} in {:?}", expected, ids);
    }
}

#[test]
fn auto_fix_applies_non_overlapping_patches() {
    let src = "\
f :: [Int] -> Bool
f xs = if length xs == 0 then True else False

g :: Int -> IO ()
g x = putStrLn (show x)

h :: Eq a => a -> a -> Bool
h a b = not (a == b)
";
    let diags = lint_source(src, Some("Fix.hs"), &Config::default());
    let (fixed, count) = apply_fixes(src, &diags);
    assert!(count >= 3, "expected at least 3 fixes, got {}", count);
    assert!(fixed.contains("print x"));
    assert!(fixed.contains("a /= b"));
}

#[test]
fn toml_config_supports_style_presets_and_hlint_aliases() {
    let toml = r#"
[format]
style = "fourmolu"
max_line_length = 80

[lint]
disabled_rules = ["Eta reduce", "HS006"]
"#;
    let cfg = Config::from_toml_str(toml).expect("valid toml");
    assert_eq!(cfg.style, FormatStyle::Fourmolu);
    assert_eq!(cfg.indent_width, 4);
    assert!(!cfg.is_rule_enabled_with_aliases("HS005", "eta-reduce", "Eta reduce"));
    assert!(!cfg.is_rule_enabled("HS006"));
}

#[test]
fn output_renders_json_and_sarif() {
    let src = "f xs = head xs\n";
    let diags = lint_source(src, Some("A.hs"), &Config::default());
    let json = render_diagnostics(&diags, OutputFormat::Json);
    assert!(json.contains("\"rule_id\": \"HS006\""));
    let sarif = render_diagnostics(&diags, OutputFormat::Sarif);
    assert!(sarif.contains("\"version\": \"2.1.0\""));
    assert!(sarif.contains("\"ruleId\": \"HS006\""));
}

#[test]
fn diff_reports_changes() {
    let orig = "x=1\n";
    let fmt = format_source(orig, &Config::default());
    let diff = format_diff("Test.hs", orig, &fmt);
    assert!(diff.contains("-x=1"));
    assert!(diff.contains("+x = 1"));
}

#[test]
fn hs019_parenthesizes_replacement_to_preserve_precedence() {
    let src = "f a b = not (a == b) == True\n";
    let diags = lint_source(src, Some("Eq.hs"), &Config::default());
    let (fixed, count) = apply_fixes(src, &diags);
    assert_eq!(count, 1);
    assert!(fixed.contains("(a /= b) == True"), "got: {}", fixed);
}

#[test]
fn ann_pragma_handles_trailing_type_annotation() {
    let src = "\
{-# ANN foo \"HLint: ignore Eta reduce\" :: String #-}
foo :: [Int] -> [Int]
foo = \\xs -> map (+ 1) xs
";
    let diags = lint_source(src, Some("Ann.hs"), &Config::default());
    assert!(
        !diags.iter().any(|d| d.rule_id == "HS005"),
        "expected HS005 ignored via ANN with type annotation: {:?}",
        diags
    );
}

#[test]
fn eta_reduce_does_not_drop_var_referenced_in_case_or_do() {
    let src = "\
f = \\x -> (case x of Just y -> y; Nothing -> 0) x
g = \\x -> (do print x; return id) x
";
    let diags = lint_source(src, Some("EtaCaseDo.hs"), &Config::default());
    assert!(
        !diags.iter().any(|d| d.rule_id == "HS005"),
        "HS005 must not trigger when var is referenced in case/do: {:?}",
        diags
    );
}

#[test]
fn operator_and_pattern_bindings_are_linted() {
    let src = "\
(|>) :: a -> (a -> b) -> b
(|>) x f = f (head [x])
(a, b) = (length [] == 0, if True then True else False)
";
    let diags = lint_source(src, Some("OpPat.hs"), &Config::default());
    let ids: Vec<&str> = diags.iter().map(|d| d.rule_id).collect();
    assert!(ids.contains(&"HS006"), "expected HS006 in {:?}", ids);
    assert!(ids.contains(&"HS002"), "expected HS002 in {:?}", ids);
    assert!(ids.contains(&"HS001"), "expected HS001 in {:?}", ids);
    assert!(!ids.contains(&"HS007"), "unexpected HS007 in {:?}", diags);
}

#[test]
fn tuples_are_not_corrupted_by_hs001_or_hs003() {
    let src = "\
f :: Bool -> (Bool, Int)
f c = if c then (True, 1) else (False, 2)

g :: Int -> Int -> Maybe (Int, Int)
g x y = return (x, y)
";
    let diags = lint_source(src, Some("Tuple.hs"), &Config::default());
    let ids: Vec<&str> = diags.iter().map(|d| d.rule_id).collect();
    assert!(!ids.contains(&"HS001"), "HS001 must not fire on tuple branches: {:?}", diags);
    assert!(!ids.contains(&"HS003"), "HS003 must not fire on tuple argument: {:?}", diags);
}

#[test]
fn multiline_import_is_not_detached_by_sorter() {
    let src = "\
import Data.List
  ( sort
  )
import Data.Char (toUpper)
";
    let fmt = format_source(src, &Config::default());
    assert!(
        fmt.contains("import Data.List\n  (sort\n  )"),
        "multiline import was detached:\n{}",
        fmt
    );
}

#[test]
fn lexer_handles_escaped_quote_scientific_notation_qualified_qq_and_bang_lambda() {
    let src = r#"q :: Char
q = '\''

n :: Double
n = 1.0e+3 + 1e-5

sqlQuery = [Sql.sql| SELECT 1 |]
strictFn = \!x -> x
"#;
    let fmt = format_source(src, &Config::default());
    assert!(fmt.contains("1.0e+3 + 1e-5"), "scientific notation broken: {}", fmt);
    assert!(fmt.contains(r#"q = '\''"#), "escaped char literal broken: {}", fmt);
    assert!(fmt.contains("[Sql.sql| SELECT 1 |]"), "qualified QQ broken: {}", fmt);
}

#[test]
fn explicit_brace_let_does_not_close_module_layout() {
    let src = "\
a :: Int
a = let { x = 1 } in x

b :: [Int] -> Int
b xs = head xs
";
    let diags = lint_source(src, Some("ExplicitLet.hs"), &Config::default());
    assert!(
        diags.iter().any(|d| d.rule_id == "HS006"),
        "declaration after explicit let should still be linted: {:?}",
        diags
    );
}

#[test]
fn decl_scoped_hlint_ignore_works_for_hs006_and_hs020() {
    let src = "\
{- HLINT ignore foo \"Avoid partial\" -}
{- HLINT ignore bar \"Use fmap\" -}
foo :: [Int] -> Int
foo xs = head xs

bar :: Maybe Int -> Maybe Int
bar = liftM (+ 1)
";
    let diags = lint_source(src, Some("IgnoreTokenRules.hs"), &Config::default());
    assert!(!diags.iter().any(|d| d.rule_id == "HS006"), "HS006 should be ignored: {:?}", diags);
    assert!(!diags.iter().any(|d| d.rule_id == "HS020"), "HS020 should be ignored: {:?}", diags);
}

#[test]
fn config_supports_multiline_array_and_rejects_unknown_key() {
    let multiline = r#"
[lint]
disabled_rules = [
  "HS006",
  "Eta reduce",
]
"#;
    let cfg = Config::from_toml_str(multiline).expect("multiline array should parse");
    assert!(!cfg.is_rule_enabled("HS006"));
    assert!(!cfg.is_rule_enabled_with_aliases("HS005", "eta-reduce", "Eta reduce"));

    let bad = "[format]\nmax_line_len = 80\n";
    assert!(Config::from_toml_str(bad).is_err(), "unknown key should error");
}

#[test]
fn formatter_preserves_template_haskell_splices() {
    let src = "x = $(deriveJSON defaultOptions ''User)\ny = $mySplice\nz = f $ g x\n";
    let fmt = format_source(src, &Config::default());
    assert!(fmt.contains("$(deriveJSON"), "TH splice broken: {}", fmt);
    assert!(fmt.contains("$mySplice"), "TH var splice broken: {}", fmt);
    assert!(fmt.contains("f $ g x"), "normal $ operator broken: {}", fmt);
}

#[test]
fn eta_reduce_respects_let_binding_references() {
    let src = "f = \\x -> (let y = x in const y) x\n";
    let diags = lint_source(src, Some("EtaLet.hs"), &Config::default());
    assert!(
        !diags.iter().any(|d| d.rule_id == "HS005"),
        "HS005 must not drop variable referenced inside let bindings: {:?}",
        diags
    );
}

#[test]
fn import_sorter_handles_dash_operator_and_package_imports() {
    let src = "\
import \"base\" Data.List (sort)
import Foo ((-->), bar)
";
    let fmt = format_source(src, &Config::default());
    assert!(fmt.contains("import Foo ((-->), bar)"), "operator import broken: {}", fmt);
    assert!(fmt.contains("import \"base\" Data.List (sort)"), "package import broken: {}", fmt);
}

#[test]
fn lexer_handles_crlf_cpp_continuation_and_context_sensitive_qualified_binding() {
    let src = "#define FOO \\\r\n  1\r\nqualified = if True then True else False\r\n";
    let tokens = tokenize(src);
    let cpp_count = tokens
        .iter()
        .filter(|t| t.kind == TokenKind::CppDirective)
        .count();
    assert_eq!(cpp_count, 1);
    let diags = lint_source(src, Some("Crlf.hs"), &Config::default());
    assert!(
        diags.iter().any(|d| d.rule_id == "HS001"),
        "context-sensitive `qualified` binding should be linted: {:?}",
        diags
    );
}

fn fix(src: &str) -> String {
    apply_fixes(src, &lint_source(src, None, &Config::default())).0
}

#[test]
fn fixes_never_drop_code_the_parser_does_not_understand() {
    for src in [
        "f x xs = not (x `elem` xs)\n",
        "f n = return (n `div` 2)\n",
        "f x xs = if (x `elem` xs) then 1 else 0\n",
        "f s = pure (s { count = 1 })\n",
        "f n = putStrLn (show n `mappend` \"!\")\n",
        "f = \\x -> h x `div` 2\n",
        "f = return (x :: Int)\n",
        "f = \\x -> g [y | y <- x] x\n",
        "f x y z = not (x == y `implies` z)\n",
        "f = \\x -> g x { a = 1 }\n",
    ] {
        assert_eq!(fix(src), src);
    }
}

#[test]
fn fixes_keep_complete_operands_and_precedence() {
    for (src, expected) in [
        ("f x y = not (x == y `mod` 2)\n", "f x y = (x /= y `mod` 2)\n"),
        ("f x = putStrLn (show (x :: Int))\n", "f x = print (x :: Int)\n"),
        ("f a b c = a && if b || c then True else False\n", "f a b c = a && (b || c)\n"),
        ("f x = return(x)\n", "f x = return x\n"),
        ("f x y = map (x +) (map (y +) z)\n", "f x y = map ((x +) . (y +)) z\n"),
        ("f x xs = g (length xs == 0) `seq` x\n", "f x xs = g (null xs) `seq` x\n"),
    ] {
        assert_eq!(fix(src), expected);
    }
}

#[test]
fn fixes_do_not_shift_layout_blocks_or_drop_comments() {
    for src in [
        "f x = if (x) then do a\n                     b\n      else c\n",
        "f c = if c -- why\n  then True else False\n",
    ] {
        assert_eq!(fix(src), src);
    }
    // Tabs reach column 9, so two spaces would move `then` out of the statement
    let src = "h = do\n    if c\n\tthen a\n\telse b\n";
    assert_eq!(fix(src), "h = do\n    if c\n        then a\n        else b\n");
}

#[test]
fn formatter_preserves_layout_alignment() {
    let cfg = Config::default();
    for src in [
        "f = let  x = 1\n         y = 2\n    in x + y\n",
        "g m=case m of Just n -> n\n              Nothing -> 0\n",
        "f = \\ !x -> x\n",
        "g= \\case Just n -> n\n         Nothing -> 0\n",
    ] {
        assert_eq!(format_source(src, &cfg), src);
    }
    // Only the aligned line is left alone; the rest is still formatted
    let src = "a=1\nf = let  x = 1\n         y = 2\n    in x\n";
    assert!(format_source(src, &cfg).starts_with("a = 1\nf = let  x = 1\n"));

    let src = "h = do\n    if c\n\tthen a\n\telse b\n";
    assert_eq!(
        format_source(src, &cfg),
        "h = do\n    if c\n        then a\n        else b\n"
    );
}

#[test]
fn fixes_do_not_make_definitions_self_referential() {
    for src in [
        "instance Functor P where\n  fmap = liftM\n",
        "concatMap f xs = concat (map f xs)\n",
        "null xs\n  | True = length xs == 0\n",
    ] {
        let diags = lint_source(src, None, &Config::default());
        assert!(diags.iter().any(|d| matches!(d.rule_id, "HS020" | "HS014" | "HS002")));
        assert_eq!(fix(src), src);
    }
}

#[test]
fn fixes_do_not_leave_redundant_parentheses() {
    for (src, expected) in [
        ("f xs = map (\\x -> show x) xs\n", "f xs = map show xs\n"),
        ("f y xs = map (\\x -> g y x) xs\n", "f y xs = map (g y) xs\n"),
        ("f y m = forM_ m $ \\x -> g y x\n", "f y m = forM_ m $ g y\n"),
        ("f x = g (if x then True else False)\n", "f x = g x\n"),
    ] {
        assert_eq!(fix(src), expected);
    }
}

#[test]
fn multiline_fixes_apply_only_when_inner_blocks_survive() {
    assert_eq!(
        fix("f a b = not (elem a\n  (g b))\n"),
        "f a b = notElem a (g b)\n"
    );
    assert_eq!(
        fix("f x = ((g x\n  y))\n"),
        "f x = (g x\n  y)\n"
    );
    // `b` would no longer line up with `a`
    let src = "f = ((do a\n         b))\n";
    assert_eq!(fix(src), src);
}

#[test]
fn diff_is_a_unified_diff() {
    let old = "a\nb\nc\nd\ne\nf\ng\nh\ni\nj\nk\nl";
    let new = "a\nB\nc\nd\ne\nf\ng\nh\ni\nj\nk\nnew\nl\n";
    assert_eq!(
        format_diff("M.hs", old, new),
        "--- M.hs\n+++ M.hs (formatted)\n\
         @@ -1,5 +1,5 @@\n a\n-b\n+B\n c\n d\n e\n\
         @@ -9,4 +9,5 @@\n i\n j\n k\n-l\n\\ No newline at end of file\n+new\n+l\n"
    );
}

#[test]
fn fix_source_repeats_until_stable() {
    let src = "f xs = if (length xs == 0) then True else False\ng xs = map a (map b (map c xs))\n";
    let (fixed, _, remaining) = fix_source(src, None, &Config::default());
    assert!(fixed.starts_with("f xs = (null xs)\ng xs = map ("), "got: {}", fixed);
    assert!(!fixed.contains("(map"), "got: {}", fixed);
    assert!(remaining.iter().all(|d| d.fix.is_none()));
}
