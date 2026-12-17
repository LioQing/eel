mod common;

use common::{
    SourceFile, assert_exit, assert_failure, assert_source_diagnostic, assert_success, cli,
};

#[test]
fn test_no_file_argument_exits_cleanly_on_eof() {
    let output = cli().output().unwrap();
    assert_success(&output, "", "");
}

#[test]
fn test_removed_standard_library_flags_are_rejected() {
    for flag in ["--no-std", "--no-prelude"] {
        let output = cli().arg(flag).output().unwrap();
        assert_failure(&output, &format!("Unknown option `{flag}`"));
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("Usage: eel [--] [<path-to-file> [<arg>...]]"));
    }
}

#[test]
fn test_options_after_the_script_are_arguments() {
    let file = SourceFile::new(
        r#"import std.io.Io
        let args <- Io.args;
        let [a, b, c] = args;
        Io.print(a + b + c)."#,
    );
    let output = cli()
        .arg("--")
        .arg(&file.0)
        .args(["--flag", "--", "two words"])
        .output()
        .unwrap();
    assert_success(&output, "--flag--two words", "");
}

#[test]
fn test_missing_source_file_fails_without_panicking() {
    let file = SourceFile::new("0");
    let missing = file.0.with_extension("missing");
    let output = cli().arg(&missing).output().unwrap();
    assert_failure(&output, "Failed to read source file");
    assert_source_diagnostic(&output, &missing);
}

#[test]
fn test_directory_source_fails_without_panicking() {
    let output = cli().arg(std::env::temp_dir()).output().unwrap();
    assert_failure(&output, "Failed to read source file");
}

#[test]
fn test_non_utf8_source_fails_without_panicking() {
    let file = SourceFile::new([0xff, 0xfe]);
    let output = file.run();
    assert_failure(&output, "Failed to read source file");
    assert_source_diagnostic(&output, &file.0);
}

#[test]
fn test_lex_error_prevents_all_program_execution() {
    for source in [
        "Io.print(123456789)..bind(fn(_) { Io.return(9223372036854775808). }).",
        "let x = 9223372036854775808 Io.print(123456789).",
        "Io.eprint(123456789)..bind(fn(_) { Io.return(-9223372036854775809). }).",
    ] {
        let file = SourceFile::new(format!("import std.io.Io\n{source}"));
        let output = file.run();
        assert_failure(&output, "Invalid integer literal");
        assert_source_diagnostic(&output, &file.0);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("Lexing failed"), "{stderr}");
        assert!(
            !stderr.lines().any(|line| line.trim() == "123456789"),
            "{stderr}"
        );
    }
}

#[test]
fn test_syntax_error_fails_with_source_diagnostic() {
    let file = SourceFile::new("let x =");
    let output = file.run();
    assert_failure(&output, "Parsing failed");
    assert_source_diagnostic(&output, &file.0);
    assert!(String::from_utf8_lossy(&output.stderr).contains("expected"));
}

#[test]
fn test_empty_source_fails() {
    let output = SourceFile::new("").run();
    assert_failure(&output, "Parsing failed");
}

#[test]
fn test_recovered_ast_is_not_evaluated() {
    let file = SourceFile::new("import std.io.Io\nIo.print(99)..bind(fn(_) { let x = }).");
    let output = file.run();
    assert_failure(&output, "Parsing failed");
    assert_source_diagnostic(&output, &file.0);
}

#[test]
fn test_runtime_error_fails_with_source_diagnostic() {
    let file = SourceFile::new("missing_variable");
    let output = file.run();
    assert_failure(&output, "Variable `missing_variable` not found");
    assert_source_diagnostic(&output, &file.0);
}

#[test]
fn test_explicit_error_aborts_the_rest_of_the_program() {
    let file = SourceFile::new(
        "import std.io.Io\nlet message = \"stop here\";\nlet _ = error(message).;\nIo.print(42).",
    );
    let output = file.run();
    assert_failure(&output, "stop here");
    assert_source_diagnostic(&output, &file.0);
}

#[test]
fn test_file_result_sets_exit_code_without_printing() {
    for (source, code) in [
        ("0", 0),
        ("255", 255),
        ("255u", 255),
        ("import std.io.Io\nIo.return(42u).", 42),
        ("unit", 0),
        ("let value = 42;", 0),
        ("let { value = fn() 42 }", 0),
    ] {
        assert_exit(&SourceFile::new(source).run(), code, "", "");
    }
}

#[test]
fn test_invalid_exit_codes_have_source_diagnostics() {
    for (source, message) in [
        ("-1", "Expected exit code to be in 0..=255, but got -1"),
        ("256", "Expected exit code to be in 0..=255, but got 256"),
        ("256u", "Expected exit code to be in 0..=255, but got 256"),
        ("(1, 2)", "Expected an integer exit code or `unit`"),
    ] {
        let file = SourceFile::new(source);
        let output = file.run();
        assert_failure(&output, message);
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_success_preserves_program_output() {
    let output =
        SourceFile::new("import std.io.Io\nIo.println(99)..bind(fn(_) { Io.return(42). }).").run();
    assert_exit(&output, 42, "99\n", "");
}

#[test]
fn test_stderr_program_output_does_not_count_as_failure() {
    let output =
        SourceFile::new("import std.io.Io\nIo.eprintln(99)..bind(fn(_) { Io.return(0). }).").run();
    assert_success(&output, "", "99\n");
}
