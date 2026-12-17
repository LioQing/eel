use std::{io::Write, path::Path, process::Stdio};

mod common;

use common::{SourceFile, assert_exit, assert_failure, assert_source_diagnostic, cli, run_file};

const CONS_STDOUT: &str = concat!(
    "cons(x=1, xs=cons(x=2, xs=cons(x=3, xs=nil())))\n",
    "cons(x=2, xs=cons(x=4, xs=cons(x=6, xs=nil())))\n",
    "3\n",
);

fn assert_example(path: &str, code: u8, expected_stdout: &str) {
    let output = run_file(Path::new(env!("CARGO_MANIFEST_DIR")).join(path));
    assert_exit(&output, code, expected_stdout, "");
}

#[test]
fn test_fibonacci_example_returns_55() {
    assert_example("examples/fib.eel", 55, "");
}

#[test]
fn test_cons_example_prints_lists_and_length_then_returns_zero() {
    assert_example("examples/cons.eel", 0, CONS_STDOUT);
}

#[test]
fn test_list_example_prints_lists_without_unit_bodies() {
    assert_example(
        "examples/list.eel",
        0,
        concat!(
            "List(Cons(x=1, List(Cons(x=2, List(Cons(x=3, List(Nil())))))))\n",
            "List(Cons(x=2, List(Cons(x=4, List(Cons(x=6, List(Nil())))))))\n",
            "3\n",
        ),
    );
}

#[test]
fn test_typed_list_example_prints_integer_boolean_and_scalar_lengths() {
    assert_example("examples/typed_list.eel", 0, "3\n1\n2\n");
}

#[test]
fn test_imports_example_loads_a_directory_module() {
    assert_example("examples/imports/main.eel", 0, "2\n");
}

#[test]
fn test_option_example_prints_found_and_default_scores() {
    assert_example("examples/option.eel", 0, "42\n0\n");
}

#[test]
fn test_result_example_prints_a_quotient_and_a_short_circuited_error() {
    assert_example("examples/result.eel", 0, "42\nCannot divide by zero\n");
}

#[test]
fn test_row_walkthrough_runs_the_body_only_once() {
    assert_example(
        "examples/row.eel",
        0,
        "Ada: 36\nAda: 36, next year: 37\nAda is an adult at 36\nJo does not match Adult\n",
    );
}

#[test]
fn test_tsv_validator_reads_named_files() {
    let script = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/tsv_validator.eel");
    let run = |path: &Path| cli().arg(&script).arg(path).output().unwrap();
    let valid = SourceFile::new("Ada\t36\n");
    assert_exit(&run(&valid.0), 0, "Valid rows: 1\n", "");
    let invalid = SourceFile::new("Ada\t36\nmissing-tab\n");
    assert_exit(
        &run(&invalid.0),
        1,
        "",
        "line 2: expected two tab-separated fields\n",
    );
    let missing = valid.0.with_extension("missing");
    assert_failure(
        &run(&missing),
        &format!("Cannot open {}", missing.display()),
    );
}

#[test]
fn test_tsv_validator_reads_piped_input_and_reports_only_the_first_error() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/tsv_validator.eel");
    for (input, code, stdout, stderr) in [
        ("Ada\t36\r\nGrace\t85", 0, "Valid rows: 2\n", ""),
        (
            "Ada\t36\nGrace\tunknown\nmissing-tab\n",
            1,
            "",
            "line 2: age must be an unsigned integer\n",
        ),
    ] {
        let mut child = cli()
            .arg(&path)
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
        assert_exit(&child.wait_with_output().unwrap(), code, stdout, stderr);
    }
}

#[test]
fn test_invalid_example_fails_with_source_diagnostic() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/invalid-example.eel");
    let output = run_file(&path);
    assert_failure(&output, "Parsing failed");
    assert_source_diagnostic(&output, &path);
}
