mod common;

use common::{
    SourceFile, assert_exit, assert_failure, assert_source_diagnostic, assert_success, cli,
};

#[test]
fn test_monad_operations_require_local_bindings() {
    for (source, name) in [
        ("let x <- io.io_return(1). x", "bind"),
        ("return(1).", "return"),
    ] {
        assert_failure(
            &SourceFile::new(source).run(),
            &format!("Variable `{name}` not found"),
        );
    }
}

#[test]
fn test_monad_constructor_is_not_builtin() {
    assert_failure(
        &SourceFile::new("Monad").run(),
        "Variable `Monad` not found",
    );
}

#[test]
fn test_generic_chain_with_custom_and_io_monads() {
    let output = SourceFile::new(
        "let increment = fn((bind, return), action) {
             let x <- action
             return(x + 1).
         }
         let Identity = (fn(x, next) next(x)., fn(x) x)
         let n = increment(Identity, 40).
         let plan = increment(io.IoMonad, io.io_return(n).).
         io.Io(io.io_bind(plan, io.print).)",
    )
    .run();
    assert_success(&output, "42\n", "");
}

#[test]
fn test_nested_let_bind_captures_results() {
    let file = SourceFile::new(
        "io.Io(case io.IoMonad {
            (bind, return) => {
                let x <- return(20).
                let y <- return(x + 2).
                let _ <- io.print(y).
                return(x + y).
            }
        })",
    );
    assert_exit(&file.run(), 42, "22\n", "");
}

#[test]
fn test_let_bind_uses_local_operator_and_defers_body() {
    let file = SourceFile::new(
        "let opr 9 bind = fn(x, next) { case x { 0 => 42 _ => next(x). } }
        let x <- 1
        let _ <- (x - 1)
        missing",
    );
    assert_exit(&file.run(), 42, "", "");
}

#[test]
fn test_bind_destructures_the_result_with_pattern_fixity() {
    let file = SourceFile::new(
        "let (bind, return) = io.IoMonad
         io.Io(let (x, opr 1 sub) <- return((10, -)).
            return(x sub 3 sub 2).)",
    );
    assert_exit(&file.run(), 9, "", "");
}

#[test]
fn test_bind_pattern_mismatch_only_errors_when_continuation_runs() {
    let source = "let (x,) <- 0 missing";
    let skip = SourceFile::new(format!("let bind = fn(a, next) 42 {source}"));
    assert_exit(&skip.run(), 42, "", "");
    let run = SourceFile::new(format!("let bind = fn(a, next) next(a). {source}"));
    assert_failure(&run.run(), "did not match value 0");
}

#[test]
fn test_requested_io_expression() {
    let output =
        SourceFile::new("io.Io(io.io_bind((fn(n) { io.io_return(n + 1). })(5)., io.print).)").run();
    assert_success(&output, "6\n", "");
}

#[test]
fn test_bind_sequences_actions_and_preserves_lexical_capture() {
    let output = SourceFile::new(
        "let io_bind = io.io_bind
         let offset = 40
         let next = fn(n) { io.print(n + offset). }
         let offset = 99
         io.Io(io.print(1).
             io_bind fn(u) { case u { unit => io.io_return(2). } }
             io_bind next
             io_bind fn(_) { io.eprint(3). }
             io_bind fn(_) { io.print(4). }
             io_bind fn(_) { io.io_return(5). })",
    )
    .run();
    assert_exit(&output, 5, "1\n42\n4\n", "3\n");
}

#[test]
fn test_evaluating_structs_does_not_run_them() {
    for source in [
        "let _ = io.print(99). let _ = io.eprint(99). 42",
        "let _ = io.Io(io.print(99).) 42",
        "let _ = io.Io(io.print(99).). 42",
        "let _ = (io.print(99).). 42",
        "let _ = io.io_bind(io.print(99)., fn(_) { missing }). 42",
        "let Print = io.Print let plan = io.print(99). case plan { Print(x) => { x - 57 } }",
        "let (Io, Print) = (io.Io, io.Print)
         let wrapped = io.Io(io.print(99).) case wrapped { Io(Print(x)) => { x - 57 } }",
    ] {
        assert_exit(&SourceFile::new(source).run(), 42, "", "");
    }
}

#[test]
fn test_only_a_direct_io_result_runs_once() {
    for source in [
        "io.print(99).",
        "io.Io(io.print(99).).",
        "let box = fn(x) { x } box(io.Io(io.print(99).))",
        "io.Io(io.io_return(io.Io(io.print(99).)).)",
    ] {
        let file = SourceFile::new(source);
        let output = file.run();
        assert_failure(&output, "Expected an integer exit code or `unit`");
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_bundled_action_aliases_keep_their_original_behavior() {
    let output = SourceFile::new(
        "let Wrap = io.Io
         let Out = io.Print
         let Err = io.Eprint
         let Print = io.IoReturn
         let Then = io.IoBind
         Wrap(Then(Out(6), fn(_) { Then(Err(7), fn(_) { Print(42) }) }))",
    )
    .run();
    assert_exit(&output, 42, "6\n", "7\n");
}

#[test]
fn test_user_defined_io_wrapper_is_not_run() {
    for (source, args) in [
        ("let Io = fn(plan) plan Io(io.Print(6))", &[][..]),
        (
            "let Io = fn(plan) plan let Print = fn(value) unit Io(Print(6))",
            &["--no-std"][..],
        ),
    ] {
        let file = SourceFile::new(source);
        let output = cli().args(args).arg(&file.0).output().unwrap();
        assert_failure(&output, "Expected an integer exit code or `unit`");
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_user_defined_actions_cannot_replace_bundled_actions() {
    for source in [
        "let Print = fn(value) unit io.Io(Print(6))",
        "let Eprint = fn(value) unit io.Io(Eprint(6))",
        "let IoReturn = fn(value) unit io.Io(IoReturn(42))",
        "let IoBind = fn(plan, next) unit io.Io(IoBind(io.Print(6), io.print))",
        "let Print = fn(value) unit let Alias = Print io.Io(Alias(6))",
        "let Fake = fn(value) unit let Print = Fake io.Io(Print(6))",
    ] {
        let file = SourceFile::new(source);
        let output = file.run();
        assert_failure(&output, "Expected an IO action (`IoReturn`");
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_invalid_io_result_preserves_earlier_output() {
    let file = SourceFile::new("io.Io(io.io_bind(io.print(7)., fn(_) { io.io_return(256). }).)");
    let output = file.run();
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert_eq!(output.stdout, b"7\n");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("Expected exit code to be in 0..=255, but got 256"),
        "{stderr}"
    );
    assert_source_diagnostic(&output, &file.0);
}

#[test]
fn test_malformed_io_is_a_runtime_diagnostic() {
    for (source, message) in [
        ("io.Io()", "Expected 1 arguments for function `Io`"),
        ("io.Io(42)", "Expected an IO action struct"),
        ("io.Io(io.print(42))", "Expected an IO action (`IoReturn`"),
        (
            "io.Io(io.IoReturn())",
            "Expected 1 arguments for function `IoReturn`",
        ),
        (
            "io.Io(io.io_bind(42, io.print).)",
            "Expected an IO action struct",
        ),
        (
            "io.Io(io.io_bind(io.print(42)., 0).)",
            "Expected a unary function",
        ),
        (
            "io.Io(io.io_bind(io.print(42)., fn() { unit }).)",
            "Expected a unary function",
        ),
        (
            "io.Io(io.io_bind(io.io_return(42)., fn(x) { x }).)",
            "Expected an IO action struct",
        ),
        (
            "io.Io(io.io_bind(io.io_return(42)., fn(x) { io.print(x) }).)",
            "Expected an IO action (`IoReturn`",
        ),
    ] {
        let file = SourceFile::new(source);
        let output = file.run();
        assert_failure(&output, message);
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_failure_stops_later_actions_but_keeps_earlier_output() {
    let output = SourceFile::new(
        "let io_bind = io.io_bind
         io.Io(io.print(1). io_bind fn(_) { missing } io_bind fn(_) { io.print(2). })",
    )
    .run();
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert_eq!(output.stdout, b"1\n");
    assert!(String::from_utf8_lossy(&output.stderr).contains("Variable `missing` not found"));
}
