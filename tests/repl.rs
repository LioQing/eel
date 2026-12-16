mod common;

use std::{
    io::Write,
    process::{Output, Stdio},
};

use common::{SourceFile, assert_failure, assert_success, cli};

fn run_repl(input: &str) -> Output {
    let mut lines = input.split_inclusive('\n');
    let input: String = lines
        .next()
        .into_iter()
        .chain(lines.map(|line| line.strip_prefix("         ").unwrap_or(line)))
        .collect();

    let mut child = cli()
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(input.as_bytes())
        .unwrap();
    child.wait_with_output().unwrap()
}

#[test]
fn test_repl_remembers_bindings_fixity_and_it_until_quit() {
    let output = run_repl(
        "let x = 10
         let opr 1 sub = -
         x sub 3 sub 2
         let x = x + 1
         x + it
         :q
         999\n",
    );
    assert_success(&output, "9\n20\n", "");
}

#[test]
fn test_repl_prints_and_matches_new_primitives() {
    let output = run_repl(
        "let values = (42u, '🦀', true, false)
         values
         case values { (42u, '🦀', true, false) => 1, _ => 0 }
         case 42u { 42 => 0, 42u => 1 }
         let f = fn(42u, '\\n', false) { 'x' }
         f(42u, '\\n', false).
         ('\\'', '\\\\', '\\n', '\\r', '\\t', '\\0')\n",
    );
    assert_success(
        &output,
        "(42u, '🦀', true, false)\n1\n1\n'x'\n('\\'', '\\\\', '\\n', '\\r', '\\t', '\\0')\n",
        "",
    );
}

#[test]
fn test_repl_omits_literal_unit_bodies_when_printing() {
    let output = run_repl(
        "let Tag = fn(x) { unit }
         Tag
         Tag(42)
         fn() { unit }
         fn() { fn() { unit } }
         let Box = fn(x) { x }
         Box
         Box(42)
         fn() { let x = 42; }\n",
    );
    assert_success(
        &output,
        "fn Tag(x)\nTag(x=42)\nfn()\nfn() { fn() }\nfn Box(x) { x }\nBox(x=42) { x }\nfn() { let x = 42; unit }\n",
        "",
    );
}

#[test]
fn test_repl_displays_arrays_and_escaped_strings() {
    let output = run_repl(
        "import std.array
         import std.str
         let Str = fn() unit
         array.Array().push_back(42)..push_back(unit).
         (\"🦀\\\"\".push_back('\\n')., str.Str.new()., Str())\n",
    );
    assert_success(&output, "[42, unit]\n(\"🦀\\\"\\n\", \"\", Str())\n", "");
}

#[test]
fn test_repl_persists_and_matches_tuples() {
    let output = run_repl(
        "let pair = (20, (22,))
         pair
         case it { (a, (b,)) => { a + b } }
         let x = it; { (x,) }\n",
    );
    assert_success(&output, "(20, (22,))\n42\n(42,)\n", "");
}

#[test]
fn test_repl_persists_aliases_and_recovers_from_failed_patterns() {
    let output = run_repl(
        "let ((0, x) | (1, x)) as whole = (1, 42)
         let ((0, x) | (1, x)) as whole = (2, 0)
         let (x, _) | (_, _) = (99, 0)
         whole
         x\n",
    );
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert_eq!(output.stdout, b"(1, 42)\n42\n");
    let stderr = String::from_utf8(output.stderr).unwrap();
    assert!(stderr.contains("did not match value"), "{stderr}");
    assert!(
        stderr.contains("Expected 1 names to bind to, but got 0"),
        "{stderr}"
    );
}

#[test]
fn test_repl_evaluates_a_multiline_recursive_definition() {
    let output = run_repl(
        ":{
         let sum = fn(n) {
             case n {
                 0 => 0,
                 _ => { n + sum(n - 1). }
             }
         };
         :}
         sum(4).",
    );
    assert_success(&output, "10\n", "");
}

#[test]
fn test_repl_drops_a_deep_list_when_rebinding() {
    let output = run_repl(
        "let Cons = fn(head, tail) unit
         let build = fn(n, tail) case n { 0 => tail, _ => build(n - 1, Cons(n, tail)). }
         let list = build(20000, unit).
         case list { Cons(head, _) => head }
         let list = unit
         42
         :quit\n",
    );
    assert_success(&output, "1\n42\n", "");
}

#[test]
fn test_repl_keeps_a_shared_deep_tail_until_its_last_owner_is_rebound() {
    let output = run_repl(
        "let Cons = fn(head, tail) unit
         let build = fn(n, tail) case n { 0 => tail, _ => build(n - 1, Cons(n, tail)). }
         let tail = build(20000, unit).
         let left = Cons(41, tail)
         let right = Cons(42, tail)
         let tail = unit
         let left = unit
         case right { Cons(_, Cons(head, _)) => head }
         let right = unit
         42
         :quit\n",
    );
    assert_success(&output, "1\n42\n", "");
}

#[test]
fn test_repl_persists_a_multiline_recursive_group_and_operator() {
    let output = run_repl(
        "42
         :{
         let {
             odd = fn(n) { case n { 0 => 0, _ => even(n - 1). } };
             even = fn(n) { case n { 0 => 1, _ => odd(n - 1). } };
             opr 2 sub = fn(a, b) { a - b }
         }
         :}
         it
         even(4).
         odd(4).
         10 sub 3 sub 2\n",
    );
    assert_success(&output, "42\n42\n1\n0\n9\n", "");
}

#[test]
fn test_repl_recovers_from_errors_and_reports_the_original_definition() {
    let output = run_repl(
        "40
         :{
         let bad = fn() {
             missing
         }
         :}
         bad().
         let x =
         9223372036854775808
         it + 2
         :quit\n",
    );
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert_eq!(std::str::from_utf8(&output.stdout).unwrap(), "40\n42\n");
    let stderr = std::str::from_utf8(&output.stderr).unwrap();
    for expected in [
        "<repl:2>:2:5",
        "Variable `missing` not found",
        "found end of input",
        "Invalid integer literal",
    ] {
        assert!(stderr.contains(expected), "{stderr}");
    }
}

#[test]
fn test_repl_reports_a_missing_field_at_its_name() {
    let output = run_repl("let α = fn(x) { let y = x; missing_result };\nα(42).y\nα(42).β\n");
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert_eq!(std::str::from_utf8(&output.stdout).unwrap(), "42\n");
    let stderr = std::str::from_utf8(&output.stderr).unwrap();
    assert!(stderr.contains("<repl:3>:1:7"), "{stderr}");
    assert!(stderr.contains("Struct `α` has no field `β`"), "{stderr}");
    assert!(stderr.contains("<repl:1>:1:11"), "{stderr}");
    assert!(stderr.contains("Constructor defined here"), "{stderr}");
}

#[test]
fn test_repl_reports_the_failed_pattern_and_its_argument_across_submissions() {
    let output = run_repl("let α = 1;\nlet f = fn(1, (x, y)) { x };\nf(α, 42)\n");
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert!(output.stdout.is_empty(), "{output:?}");
    let stderr = std::str::from_utf8(&output.stderr).unwrap();
    for expected in [
        "Pattern (x, y) did not match value 42",
        "<repl:2>:1:15",
        "<repl:3>:1:6",
        "Argument passed here",
    ] {
        assert!(stderr.contains(expected), "{stderr}");
    }
    assert_eq!(stderr.matches("Error:").count(), 1, "{stderr}");
}

#[test]
fn test_repl_reports_the_operand_that_failed_to_match() {
    let output = run_repl("let f = fn(x, (y, z)) { x };\n0 f 42\n");
    let stderr = std::str::from_utf8(&output.stderr).unwrap();
    for expected in [
        "Pattern (y, z) did not match value 42",
        "<repl:2>:1:5",
        "Argument passed here",
    ] {
        assert!(stderr.contains(expected), "{stderr}");
    }
}

#[test]
fn test_file_mode_requires_a_semicolon_after_a_let_initializer() {
    let file = SourceFile::new("let x = 42");
    assert_failure(&file.run(), "Parsing failed");
}

#[test]
fn test_repl_runs_io_only_for_expression_results() {
    let output = run_repl(
        "import std.io
         42
         let action = io.Io.println(7)..bind(fn(_) { io.Io.eprintln(8). })..bind(fn(_) { io.Io.return(9). }).
         it
         action
         it + 1
         action\n",
    );
    assert_success(&output, "42\n42\n7\n9\n10\n7\n9\n", "8\n8\n");
}

#[test]
fn test_repl_io_failure_preserves_it_and_the_original_error_location() {
    let output = run_repl(
        "42
         let bad = fn(x) { missing }
         import std.io
         let action = io.Io.println(7)..bind(bad).
         action
         it\n",
    );
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert_eq!(output.stdout, b"42\n7\n42\n");
    let stderr = String::from_utf8(output.stderr).unwrap();
    assert!(stderr.contains("<repl:2>:1:19"), "{stderr}");
    assert!(stderr.contains("Variable `missing` not found"), "{stderr}");
}
