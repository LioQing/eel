mod common;

use common::{SourceFile, assert_exit, assert_failure, assert_source_diagnostic, assert_success};

fn io_source(source: &str) -> SourceFile {
    SourceFile::new(format!("import std.io\n{source}"))
}

#[test]
fn test_inspect_prints_on_evaluation_and_returns_its_argument() {
    let file = SourceFile::new("let pending = inspect(40); inspect(2). + pending.");
    assert_exit(&file.run(), 42, "2\n40\n", "");
}

#[test]
fn test_let_bind_requires_a_bind_field() {
    for (source, message) in [
        ("let x <- 1; x", "Primitive type `int` has no field `bind`"),
        (
            "let bind = fn(value, next) next(value).;
             let Box = fn(value) unit;
             let x <- Box(42); x",
            "Struct `Box` has no field `bind`",
        ),
    ] {
        let file = SourceFile::new(source);
        let output = file.run();
        assert_failure(&output, message);
        assert_source_diagnostic(&output, &file.0);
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
    let output = io_source(
        "let increment = fn(action, pure) {
             let x <- action;
             pure(x + 1).
         };
         let Identity = fn(value) { let bind = fn(next) next(value).; };
         let pure_identity = fn(x) Identity(x);
         let n = increment(Identity(40), pure_identity)..value;
         let plan = increment(io.Io.return(n)., io.Io.return).;
         plan.bind(io.Io.println).",
    )
    .run();
    assert_success(&output, "42\n", "");
}

#[test]
fn test_nested_let_bind_captures_results() {
    let file = io_source(
        "let x <- io.Io.return(20).;
         let y <- io.Io.return(x + 2).;
         io.Io.println(y).;
         io.Io.return(x + y).",
    );
    assert_exit(&file.run(), 42, "22\n", "");
}

#[test]
fn test_let_bind_uses_receiver_field_and_defers_body() {
    let file = SourceFile::new(
        "let bind = fn(_, _) missing_operator;
         let Pass = fn(value) { let bind = fn(next) next(value).; };
         let Skip = fn(value) { let bind = fn(_) value; };
         let x <- Pass(40);
         Skip(x + 2);
         missing_continuation",
    );
    assert_exit(&file.run(), 42, "", "");
}

#[test]
fn test_bind_destructures_the_result_with_pattern_fixity() {
    let file = io_source(
        "let (x, opr 1 sub) <- io.Io.return((10, -)).;
         io.Io.return(x sub 3 sub 2).",
    );
    assert_exit(&file.run(), 9, "", "");
}

#[test]
fn test_bind_pattern_mismatch_only_errors_when_continuation_runs() {
    let source = "let (x,) <- Action(0); missing";
    let skip = SourceFile::new(format!(
        "let Action = fn(value) {{ let bind = fn(_) 42; }}; {source}"
    ));
    assert_exit(&skip.run(), 42, "", "");
    let run = SourceFile::new(format!(
        "let Action = fn(value) {{ let bind = fn(next) next(value).; }}; {source}"
    ));
    assert_failure(&run.run(), "did not match value 0");
}

#[test]
fn test_bind_accepts_an_io_function_as_the_continuation() {
    let output =
        io_source("let action = (fn(n) { io.Io.return(n + 1). })(5).; action.bind(io.Io.println).")
            .run();
    assert_success(&output, "6\n", "");
}

#[test]
fn test_bind_accepts_a_template_as_the_continuation() {
    let output = io_source("io.Io.return(42)..bind(#(x) io.Io.println(Int() as x)).").run();
    assert_success(&output, "42\n", "");
}

#[test]
fn test_bind_sequences_actions_and_preserves_lexical_capture() {
    let output = io_source(
        "let offset = 40;
         let next = fn(n) { io.Io.println(n + offset). };
         let offset = 99;
         io.Io.println(1)..bind(fn(u) { case u { unit => io.Io.return(2). } }).
             .bind(next).
             .bind(fn(_) { io.Io.eprintln(3). }).
             .bind(fn(_) { io.Io.println(4). }).
             .bind(fn(_) { io.Io.return(5). }).",
    )
    .run();
    assert_exit(&output, 5, "1\n42\n4\n", "3\n");
}

#[test]
fn test_evaluating_structs_does_not_run_them() {
    for source in [
        "let _ = io.Io.print(99).; let _ = io.Io.eprint(99).; 42",
        "let _ = io.Io.print(99)..; 42",
        "let _ = io.Io.print(99)..bind(fn(_) { missing }); 42",
        "let _ = io.Io.print(99)..bind(fn(_) { missing }).; 42",
        "let Return = io.Return; let plan = io.Io.return(99)..plan; case plan { Return(x) => { x - 57 } }",
        "let (Io, Return) = (io.Io, io.Return);
         let wrapped = io.Io.return(99).; case wrapped { Io(Return(x)) => { x - 57 } }",
    ] {
        assert_exit(&io_source(source).run(), 42, "", "");
    }
}

#[test]
fn test_only_a_direct_io_result_runs_once() {
    for source in [
        "io.Io.print(99)",
        "io.Io.print(99)..",
        "io.Io.print(99)..bind(io.Io.print)",
        "let box = fn(x) { x }; box(io.Io.print(99).)",
        "io.Io.return(io.Io.print(99).).",
    ] {
        let file = io_source(source);
        let output = file.run();
        assert_failure(&output, "Expected an integer exit code or `unit`");
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_bundled_action_aliases_keep_their_original_behavior() {
    let output = io_source(
        "let Wrap = io.Io;
         let Send = io.Write;
         let Done = io.Return;
         let Then = io.Bind;
         Wrap(Then(Wrap(Send(io.stdout.target, \"6\\n\")), fn(_) {
             Wrap(Then(Wrap(Send(io.stderr.target, \"7\\n\")), fn(_) { Wrap(Done(42)) }))
         }))",
    )
    .run();
    assert_exit(&output, 42, "6\n", "7\n");
}

#[test]
fn test_user_defined_io_wrapper_is_not_run() {
    for source in [
        "let Io = fn(plan) plan; Io(io.Return(6))",
        "let Io = fn(plan) plan; let Return = fn(value) unit; Io(Return(6))",
    ] {
        let file = io_source(source);
        let output = file.run();
        assert_failure(&output, "Expected an integer exit code or `unit`");
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_user_defined_actions_cannot_replace_bundled_actions() {
    for source in [
        "let Write = fn(target, text) unit; io.Io(Write(io.stdout.target, \"x\"))",
        "let Flush = fn(target) unit; io.Io(Flush(io.stderr.target))",
        "let Return = fn(value) unit; io.Io(Return(42))",
        "let Bind = fn(first, next) unit; io.Io(Bind(io.Io.print(6)., io.Io.print))",
        "let Return = fn(value) unit; let Alias = Return; io.Io(Alias(6))",
        "let Fake = fn(value) unit; let Return = Fake; io.Io(Return(6))",
    ] {
        let file = io_source(source);
        let output = file.run();
        assert_failure(&output, "did not match value");
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_invalid_io_result_preserves_earlier_output() {
    let file = io_source("io.Io.println(7)..bind(fn(_) { io.Io.return(256). }).");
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
fn test_io_constructor_declares_a_union_of_bundled_plans() {
    let source = io_source(
        "
        case io.Io {
            fn(io.Bind(..) + io.Return(..) + io.Args()
               + io.RandomRange(..) + io.RandomFloat()
               + io.ReadChar(..) + io.ReadLine(..) + io.ReadAll(..) + io.IsEof(..)
               + io.IsTerminal(..)
               + io.Write(..) + io.Flush(..) + io.Open(..) + io.Close(..)) => 42,
            _ => 0
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn test_io_constructor_patterns_are_checked_at_application() {
    for (source, message) in [
        ("let _ = io.Io(42); 0", "did not match value 42"),
        (
            "let _ = io.Io(io.Io.print(42)); 0",
            "did not match value print(",
        ),
        (
            "let _ = io.Bind(io.Return(42), io.Io.print); 0",
            "Pattern Io(first) did not match value Return(",
        ),
        (
            "let Io = fn(plan) plan; let _ = io.Bind(Io(io.Return(42)), io.Io.print); 0",
            "Pattern Io(first) did not match value Io(",
        ),
    ] {
        let file = io_source(source);
        let output = file.run();
        assert_failure(&output, message);
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_malformed_io_is_a_runtime_diagnostic() {
    for (source, message) in [
        ("io.Io()", "Expected 1 arguments for function `Io`"),
        (
            "io.Io(io.Return())",
            "Expected 1 arguments for function `Return`",
        ),
        (
            "io.Io.print(42)..bind(0).",
            "Pattern fn(_) as next did not match value 0",
        ),
        (
            "io.Io.print(42)..bind(fn() { unit }).",
            "Pattern fn(_) as next did not match value fn()",
        ),
        (
            "io.Io.return(42)..bind(fn(x) { x }).",
            "Expected an IO action wrapped in `Io(plan)`",
        ),
        (
            "io.Io.return(42)..bind(fn(x) { io.Return(x) }).",
            "Expected an IO action wrapped in `Io(plan)`",
        ),
        (
            "let Io = fn(plan) plan; io.Io.return(42)..bind(fn(x) { Io(io.Return(x)) }).",
            "Expected an IO action wrapped in `Io(plan)`",
        ),
    ] {
        let file = io_source(source);
        let output = file.run();
        assert_failure(&output, message);
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_failure_stops_later_actions_but_keeps_earlier_output() {
    let output =
        io_source("io.Io.println(1)..bind(fn(_) { missing })..bind(fn(_) { io.Io.println(2). }).")
            .run();
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert_eq!(output.stdout, b"1\n");
    assert!(String::from_utf8_lossy(&output.stderr).contains("Variable `missing` not found"));
}

#[test]
fn print_actions_write_to_str_results_as_raw_text() {
    let file = SourceFile::new(
        r#"
        import std.io.Io
        let Label = fn(text) { let to_str = fn() text; };
        Io.print("🦀\"").;
        Io.println(Label("hello")).;
        Io.eprint('\t').;
        Io.eprintln(Label("warning\nnext")).
        "#,
    );
    assert_success(&file.run(), "🦀\"hello\n", "\twarning\nnext\n");
}

#[test]
fn print_actions_only_call_to_str_when_run() {
    let source = r#"
        let Bad = fn() { let to_str = fn() error("format failed").; };
        let action = io.Io.println(Bad()).;
    "#;
    assert_exit(&io_source(&format!("{source} 42")).run(), 42, "", "");

    let file = io_source(&format!("{source} action"));
    assert_failure(&file.run(), "format failed");
}

#[test]
fn print_actions_require_to_str_to_return_a_string() {
    for (source, message) in [
        (
            "io.Io.println([1]).",
            "Struct `Array` has no field `to_str`",
        ),
        (
            "let Bad = fn() { let to_str = fn() 42; }; io.Io.println(Bad()).",
            "Expected a Str",
        ),
    ] {
        let file = io_source(source);
        let output = file.run();
        assert_failure(&output, message);
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn redirected_standard_streams_are_not_terminals() {
    use std::process::Stdio;

    let file = SourceFile::new(
        "import std.io.{ Io, stdin, stdout, stderr }
         let input <- stdin.is_terminal().;
         let output <- stdout.is_terminal().;
         let diagnostics <- stderr.is_terminal().;
         let (false, false, false) = (input, output, diagnostics);
         Io.return(unit).",
    );
    let output = common::cli()
        .arg(&file.0)
        .stdin(Stdio::piped())
        .output()
        .unwrap();
    assert_success(&output, "", "");
}

#[test]
fn reads_lines_and_mixes_terminated_and_unterminated_output() {
    use std::{io::Write, process::Stdio};

    let file = SourceFile::new(
        r#"
        import std.io.Io
        Io.print(4).;
        let line <- Io.getln().;
        Io.println(line.unwrap()..parse(Int).).;
        Io.eprint(1).;
        let last <- Io.getln().;
        Io.eprintln(last.unwrap()..len().).
        "#,
    );
    let mut child = common::cli()
        .arg(&file.0)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all("2\r\n🦀x".as_bytes())
        .unwrap();
    assert_success(&child.wait_with_output().unwrap(), "42\n", "12\n");
}
