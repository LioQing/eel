mod common;
use common::SourceFile;

#[test]
fn test_run_file_api_returns_validated_exit_code() {
    for (source, code) in [
        ("42", 42),
        ("unit", 0),
        ("import std.io.Io\nIo.return(255).", 255),
    ] {
        let file = SourceFile::new(source);
        assert_eq!(eel::run_file(&file.0).unwrap(), code);
    }
}

#[test]
fn test_run_file_api_exposes_failure_stages() {
    let invalid = SourceFile::new("let x =");
    assert!(matches!(
        eel::run_file(&invalid.0),
        Err(eel::RunError::Parse)
    ));
    assert!(matches!(
        eel::run_file(invalid.0.with_extension("missing")),
        Err(eel::RunError::Source { .. })
    ));
    let runtime_error = SourceFile::new("missing_variable");
    assert!(matches!(
        eel::run_file(&runtime_error.0),
        Err(eel::RunError::Runtime)
    ));
    let lex_error = SourceFile::new("9223372036854775808");
    assert!(matches!(
        eel::run_file(&lex_error.0),
        Err(eel::RunError::Lex)
    ));
    let invalid_exit = SourceFile::new("256");
    assert!(matches!(
        eel::run_file(&invalid_exit.0),
        Err(eel::RunError::InvalidExitCode)
    ));
}
