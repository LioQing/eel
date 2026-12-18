use std::io::{self, BufRead, Write};

use chumsky::prelude::*;
use typed_arena::Arena;

use crate::lang::{
    declare::{Env, LetItem, OpSpec, ReplItem, Spanned, ValueRef},
    diagnostic::Diagnostic,
    fixity, interp, parse,
};

use super::{
    imports::Imports,
    io_action::{self, ActionError},
    source::{SourceMap, SourceOrigin},
};

const HELP: &str = "\
Enter an expression to evaluate it, `let pattern = expression` to bind the matched names,
or `let { ... }` to bind a recursive group of functions and templates.
Use `import path` or `import path.{ name, other }` at the start of a submission.
An import may end with a semicolon.
:help       Show this help
:quit, :q   Exit the REPL
:{          Begin multiline input
:}          Evaluate the multiline input";

pub fn run(
    mut input: impl BufRead,
    mut output: impl Write,
    mut diagnostics: impl Write,
    show_prompt: bool,
) -> io::Result<()> {
    let arena = Arena::new();
    let mut session = Session::new(&arena, &mut diagnostics)?;
    let mut line = String::new();
    let mut multiline: Option<String> = None;

    loop {
        if show_prompt {
            let prompt = if multiline.is_some() {
                "eel| "
            } else {
                "eel> "
            };
            write!(output, "{prompt}")?;
            output.flush()?;
        }

        line.clear();
        if input.read_line(&mut line)? == 0 {
            if show_prompt {
                writeln!(output)?;
            }
            if multiline.is_some() {
                writeln!(diagnostics, "Unterminated multiline input: expected :}}")?;
            }
            return Ok(());
        }

        let trimmed = line.trim();
        let code = if let Some(buffer) = &mut multiline {
            if trimmed != ":}" {
                buffer.push_str(&line);
                continue;
            }
            multiline.take().unwrap()
        } else {
            match trimmed {
                "" => continue,
                ":help" => {
                    writeln!(output, "{HELP}")?;
                    continue;
                }
                ":quit" | ":q" => return Ok(()),
                ":{" => {
                    multiline = Some(String::new());
                    continue;
                }
                ":}" => {
                    writeln!(
                        diagnostics,
                        "No multiline input to end. Start one with :{{."
                    )?;
                    continue;
                }
                command if command.starts_with(':') => {
                    writeln!(diagnostics, "Unknown command: {command}. See :help.")?;
                    continue;
                }
                _ => std::mem::take(&mut line),
            }
        };

        match session.submit(code, &mut input, &mut output, &mut diagnostics) {
            Ok(Some(value)) => writeln!(output, "{value}")?,
            Ok(None) => {}
            Err(SubmitError::Diagnostics(errors)) => session
                .sources
                .write_diagnostics(errors, &mut diagnostics)?,
            Err(SubmitError::Output(error)) => return Err(error),
        }
    }
}

#[derive(Debug)]
enum SubmitError {
    Diagnostics(Vec<Diagnostic>),
    Output(io::Error),
}

struct Session<'src> {
    sources: SourceMap<'src>,
    imports: Imports<'src>,
    io: io_action::State<'src>,
    next_input: usize,
    env: Env<'src>,
    specs: Vec<OpSpec<'src>>,
}

impl<'src> Session<'src> {
    fn new(arena: &'src Arena<String>, diagnostics: impl Write) -> io::Result<Self> {
        let mut sources = SourceMap::new(arena);
        let mut imports = Imports::new();
        let (env, specs) = match imports.initial_scope(&mut sources, None) {
            Ok(scope) => scope,
            Err(error) => {
                sources.write_diagnostics([error], diagnostics)?;
                return Err(io::Error::other("Failed to load the standard prelude"));
            }
        };
        Ok(Self {
            sources,
            imports,
            io: io_action::State::new(&[]),
            next_input: 1,
            env,
            specs,
        })
    }

    /// Runs any action returned by an expression before updating `it`.
    fn submit(
        &mut self,
        code: String,
        input: impl BufRead,
        output: impl Write,
        diagnostics: impl Write,
    ) -> Result<Option<ValueRef<'src>>, SubmitError> {
        let name = format!("<repl:{}>", self.next_input);
        self.next_input += 1;
        let source = self.sources.add(name, SourceOrigin::Repl, code);
        let toks = source.lex().map_err(SubmitError::Diagnostics)?;
        if toks.is_empty() {
            return Ok(None);
        }

        let eoi = source.eof();
        let (_, item) = parse::expr_and_item_parsers();
        let unit = parse::with_imports(item.map(Some).or(end().map(|_| None)))
            .parse(toks.as_slice().map(eoi, Spanned::as_parts))
            .into_result()
            .map_err(|errors| {
                SubmitError::Diagnostics(errors.into_iter().map(Into::into).collect())
            })?;

        let (mut env, mut specs) = self
            .imports
            .install(
                &mut self.sources,
                unit.imports,
                self.env.clone(),
                self.specs.clone(),
            )
            .map_err(|error| SubmitError::Diagnostics(vec![error]))?;
        let result = match unit.body {
            Some(ReplItem::Expr(expr)) => {
                let expr = fixity::resolve(expr, &specs);
                let value = match io_action::eval_and_run(
                    &expr,
                    env.clone(),
                    self.imports.io_constructors(),
                    &mut self.io,
                    input,
                    output,
                    diagnostics,
                ) {
                    Ok(value) => ValueRef::new(value),
                    Err(ActionError::Diagnostic(error)) => {
                        return Err(SubmitError::Diagnostics(vec![error]));
                    }
                    Err(ActionError::Output(error)) => return Err(SubmitError::Output(error)),
                };

                env.insert_mut("it", value.clone());

                // An implicit binding shadows any explicit fixity for `it`.
                specs.retain(|spec| spec.name != "it");
                Some(value)
            }
            Some(ReplItem::Let(LetItem { patt, init })) => {
                let (expr, next_specs) = fixity::resolve_let(&patt.value, init, &specs);
                interp::bind(&patt, &expr, &mut env)
                    .map_err(|error| SubmitError::Diagnostics(vec![error]))?;
                specs = next_specs;
                None
            }
            Some(ReplItem::LetRec(bindings)) => {
                let (bindings, next_specs) = fixity::resolve_let_rec(bindings, &specs);
                interp::bind_rec_group(&bindings, &mut env)
                    .map_err(|error| SubmitError::Diagnostics(vec![error]))?;
                specs = next_specs;
                None
            }
            None => None,
        };
        self.env = env;
        self.specs = specs;
        Ok(result)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lang::declare::{Prim, Value};

    fn new_session(arena: &Arena<String>) -> Session<'_> {
        Session::new(arena, io::sink()).unwrap()
    }

    fn submit<'src>(
        session: &mut Session<'src>,
        input: &str,
    ) -> Result<Option<ValueRef<'src>>, SubmitError> {
        session.submit(input.into(), io::empty(), io::sink(), io::sink())
    }

    fn expect_diagnostics(session: &mut Session<'_>, input: &str) -> Vec<Diagnostic> {
        match submit(session, input) {
            Err(SubmitError::Diagnostics(errors)) => errors,
            other => panic!("expected diagnostics for {input:?}, got {other:?}"),
        }
    }

    fn run_with_input(input: &str, show_prompt: bool) -> (String, String) {
        let mut output = Vec::new();
        let mut diagnostics = Vec::new();
        run(input.as_bytes(), &mut output, &mut diagnostics, show_prompt).unwrap();
        (
            String::from_utf8(output).unwrap(),
            String::from_utf8(diagnostics).unwrap(),
        )
    }

    #[test]
    fn test_prompt_collects_multiline_input_and_runs_commands() {
        let (output, diagnostics) =
            run_with_input(":help\n:{\nlet x = {\n40 + 2\n}\n:}\nx\n:q\n0\n", true);
        assert_eq!(
            output,
            format!("eel> {HELP}\neel> eel| eel| eel| eel| eel> 42\neel> ")
        );
        assert!(diagnostics.is_empty(), "{diagnostics}");
    }

    #[test]
    fn test_prompt_continues_after_command_and_evaluation_errors() {
        let (output, diagnostics) =
            run_with_input("\n:}\n:nope\nlet x =\nmissing\n42\n:quit\n0\n", false);
        assert_eq!(output, "42\n");
        for message in [
            "No multiline input to end",
            "Unknown command: :nope",
            "expected",
            "Variable `missing` not found",
        ] {
            assert!(diagnostics.contains(message), "{diagnostics}");
        }
    }

    #[test]
    fn test_prompt_handles_eof_without_evaluating_unfinished_multiline_input() {
        let (output, diagnostics) = run_with_input("42", false);
        assert_eq!(output, "42\n");
        assert!(diagnostics.is_empty(), "{diagnostics}");

        let (output, diagnostics) = run_with_input(":{\n42\n", false);
        assert!(output.is_empty(), "{output}");
        assert!(diagnostics.contains("Unterminated multiline input: expected :}"));
    }

    #[test]
    fn test_io_actions_write_to_the_repl_writers() {
        let (output, diagnostics) = run_with_input(
            "import std.io.Io\nIo.println(1)..bind(fn(_) { Io.eprintln(2). }).\n",
            false,
        );
        assert_eq!(output, "1\nunit\n");
        assert_eq!(diagnostics, "2\n");
    }

    #[test]
    fn console_input_actions_flush_stdout_and_stderr_before_reading() {
        use std::cell::Cell;

        struct FlushProbe<'a>(&'a Cell<bool>);

        impl Write for FlushProbe<'_> {
            fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
                self.0.set(false);
                Ok(bytes.len())
            }

            fn flush(&mut self) -> io::Result<()> {
                self.0.set(true);
                Ok(())
            }
        }

        struct ReadProbe<'a> {
            stdout: &'a Cell<bool>,
            stderr: &'a Cell<bool>,
            read: &'a Cell<bool>,
        }

        impl io::Read for ReadProbe<'_> {
            fn read(&mut self, _: &mut [u8]) -> io::Result<usize> {
                assert!(self.stdout.get(), "stdout must flush before reading");
                assert!(self.stderr.get(), "stderr must flush before reading");
                self.read.set(true);
                Ok(0)
            }
        }

        let arena = Arena::new();
        let mut session = new_session(&arena);
        submit(&mut session, "import std.io").unwrap();
        for action in [
            "Io.getln",
            "Io.getc",
            "Io.get_all",
            "Io.is_eof",
            "stdin.read_line",
            "stdin.read_char",
            "stdin.read_all",
            "stdin.is_eof",
        ] {
            let stdout_flushed = Cell::new(false);
            let stderr_flushed = Cell::new(false);
            let input_read = Cell::new(false);
            let input = io::BufReader::new(ReadProbe {
                stdout: &stdout_flushed,
                stderr: &stderr_flushed,
                read: &input_read,
            });
            session
                .submit(
                    format!(
                        "io.Io.print(\"prompt\").; \
                         io.Io.eprint(\"warning\").; io.{action}()."
                    ),
                    input,
                    FlushProbe(&stdout_flushed),
                    FlushProbe(&stderr_flushed),
                )
                .unwrap();
            assert!(input_read.get(), "{action} did not inspect the input");
        }
    }

    #[test]
    fn file_actions_reuse_handles_without_flushing_the_console() {
        struct NoFlush;
        impl Write for NoFlush {
            fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
                Ok(bytes.len())
            }

            fn flush(&mut self) -> io::Result<()> {
                panic!("file input must not flush the console")
            }
        }

        let arena = Arena::new();
        let mut session = new_session(&arena);
        submit(&mut session, "import std.fs.File").unwrap();
        submit(&mut session, r#"File.new("Cargo.toml")."#).unwrap();
        submit(&mut session, "let file = it.unwrap().").unwrap();
        for action in ["file.is_eof().", "file.read_line()."] {
            session
                .submit(action.into(), io::empty(), NoFlush, NoFlush)
                .unwrap();
        }
        submit(&mut session, r#"let "[package]" = it.unwrap()."#).unwrap();
        submit(&mut session, "file.close().").unwrap();
        expect_diagnostics(&mut session, "file.read_all().");
    }

    #[test]
    fn getln_reads_from_the_repl_stream_only_when_run() {
        let (output, diagnostics) = run_with_input(
            "import std.io.Io\nlet read = Io.getln()..bind(fn(x) Io.return(x.unwrap_or(\"EOF\").).).;\nread\n  🦀  \r\nit.len().\nread\n\nread\n",
            false,
        );
        assert_eq!(output, "\"  🦀  \"\n5u\n\"\"\n\"EOF\"\n");
        assert!(diagnostics.is_empty(), "{diagnostics}");
    }

    #[test]
    fn stdin_actions_share_the_stream_without_consuming_lookahead() {
        let (output, diagnostics) = run_with_input(
            "import std.io\nio.stdin.is_eof().\nio.Io.getc()..bind(fn(c) io.Io.return(c.unwrap().).).\n🦀io.stdin.read_all().\na\\b\nc",
            false,
        );
        assert_eq!(output, "false\n'🦀'\n\"a\\\\b\\nc\"\n");
        assert!(diagnostics.is_empty(), "{diagnostics}");
    }

    #[test]
    fn test_templates_as_expressions_and_bindings() {
        let (output, diagnostics) = run_with_input(
            "let identity = #{Int()};\nidentity\nit(42)\n(#(x) x)(43)\n",
            false,
        );
        assert_eq!(output, "#{Int()}\n42\n43\n");
        assert!(diagnostics.is_empty(), "{diagnostics}");
    }

    #[test]
    fn standard_templates_match_and_check_their_value_groups() {
        let (output, diagnostics) = run_with_input(
            r#"import std.templates.{ Integral, Number, Text }
Integral(-1)
Integral(1u)
Number(-1)
Number(1u)
case 1.5 { Number(x) => x, _ => unit }
Text('x')
Text("eel")
case 1.5 { Integral(..) => false, _ => true }
case true { Number(..) => false, _ => true }
case 1 { Text(..) => false, _ => true }
"#,
            false,
        );
        assert_eq!(
            output,
            "-1\n1u\n-1\n1u\n1.5\n'x'\n\"eel\"\ntrue\ntrue\ntrue\n"
        );
        assert!(diagnostics.is_empty(), "{diagnostics}");
    }

    fn assert_result(session: &mut Session<'_>, input: &str, expected: i64) {
        let result = submit(session, input).unwrap();
        assert_eq!(result.as_deref(), Some(&Value::Prim(Prim::Int(expected))));
    }

    #[test]
    fn standard_struct_equality() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        submit(&mut session, "import std.opt.Option").unwrap();
        submit(&mut session, "import std.res.Result").unwrap();
        for name in ["array", "str", "tuple"] {
            submit(&mut session, &format!("import std.{name}")).unwrap();
        }
        submit(
            &mut session,
            "let Tag = fn(value) { let eq = fn(Tag(other)) { value == other }; };",
        )
        .unwrap();
        for (input, expected) in [
            (r#"str.Str() == """#, true),
            (r#""🦀a".eq("🦀".concat("a").)."#, true),
            ("\"é\".ne(\"e\u{301}\").", true),
            (r#"["x"].contains("x")."#, true),
            ("[] == array.Array()", true),
            ("[1, 2] != [2, 1]", true),
            ("[1, 2] == [1, 3]", false),
            ("[Tag(1)] != [Tag(1)]", false),
            ("[Tag(1)] != [Tag(2)]", true),
            ("[0, fn() unit] == [1, fn() unit]", false),
            ("[fn() unit] == []", false),
            ("tuple.Tuple() == tuple.Tuple()", true),
            ("(unit,) != tuple.Tuple()", true),
            ("(Tag(1), unit).ne((Tag(1), unit)).", false),
            ("(0, fn() unit) != (1, fn() unit)", true),
            ("(fn() unit,) != tuple.Tuple()", true),
            ("Option.none(). == Option.none().", true),
            ("Option.some(fn() unit). != Option.none().", true),
            ("Option.none(). == Option.some(fn() unit).", false),
            ("Option.some(Tag(1))..ne(Option.some(Tag(2)).).", true),
            ("Result.ok([0]). == Result.ok([1]).", false),
            (r#"Result.err("x"). == Result.err("x")."#, true),
            ("Result.err(Tag(1)). != Result.err(Tag(2)).", true),
            ("Result.ok(fn() unit). != Result.err(fn() unit).", true),
            ("Result.err(fn() unit). == Result.ok(fn() unit).", false),
            (
                r#"Option.some([("🦀", Result.ok(Option.none().).)]). == Option.some([("🦀", Result.ok(Option.none().).)])."#,
                true,
            ),
            ("let xs = [(-1.0).sqrt().]; xs != xs", true),
        ] {
            let result =
                submit(&mut session, input).unwrap_or_else(|err| panic!("{input}: {err:?}"));
            assert_eq!(
                result.as_deref(),
                Some(&Value::Prim(Prim::Bool(expected))),
                "{input}"
            );
        }
    }

    #[test]
    fn derived_clamp_compares_bounds_when_forced() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        for input in [
            "-1.clamp(0, 3). == 0",
            "1.clamp(0, 3). == 1",
            "4.clamp(0, 3). == 3",
            "0u.clamp(1u, 3u). == 1u",
            "2u.clamp(1u, 3u). == 2u",
            "4u.clamp(1u, 3u). == 3u",
            r#""b".clamp("c", "d"). == "c""#,
            "let pending = 1.clamp(3, 2); true",
        ] {
            assert_eq!(
                submit(&mut session, input).unwrap().as_deref(),
                Some(&Value::Prim(Prim::Bool(true))),
                "{input}"
            );
        }
        for input in ["1.clamp(3, 2).", "1u.clamp(3u, 2u)."] {
            let errors = expect_diagnostics(&mut session, input);
            assert!(errors[0].message.contains("min <= max"), "{errors:?}");
        }
        let errors = expect_diagnostics(&mut session, "1.clamp(0, 3.0).");
        assert!(errors[0].message.contains("did not match"), "{errors:?}");
    }

    #[test]
    fn comparison_methods_and_operators_use_ordering() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        for input in [
            "import std.cmp",
            "import std.cmp.cmp_methods",
            "import std.opt.Option",
            "import std.res.Result",
            "import std.collections.{ TreeMap, TreeSet, Deque }",
            "let Key = fn(n) { let cmp = fn(Key(m)) n.cmp(m).; };",
            "let Score = fn(n) as s { let cmp = fn(Score(m)) n.cmp(m).; let _ { order = _, eq, ne, lt = _, le = _, gt = _, ge = _, min = _, max = _, clamp } = cmp_methods(s, cmp).; };",
        ] {
            submit(&mut session, input).unwrap();
        }
        for input in [
            "Key(1) < Key(2)",
            "Score(0).clamp(Score(1), Score(2)). == Score(1)",
            "cmp.Reverse(Key(1)) > cmp.Reverse(Key(2))",
            "cmp.Ordering.less(). < cmp.Ordering.equal().",
            "cmp.Ordering.equal()..then(cmp.Ordering.less().)..reverse()..is_gt().",
            "1.cmp(2)..then_with(fn() error(\"unexpected\").)..is_lt().",
            "cmp.min_by_key(1, 2, fn(_) unit). == 1",
            "cmp.max_by(1, 2, fn(_, _) cmp.Ordering.equal().). == 2",
            "cmp.clamp(4, 1, 3). == 3",
            "(-0.0).cmp(0.0)..is_lt(). && (-0.0 == 0.0)",
            "let n = (-1.0).sqrt().; n.cmp(n)..is_eq(). && (n >= n).not().",
            "Option.none(). < Option.some(fn() unit).",
            "Result.ok(fn() unit). < Result.err(fn() unit).",
            "Option.some(Result.err(1).). < Option.some(Result.err(2).).",
            "[(1, 2)] < [(1, 2, 0)]",
            "[2, fn() unit].iter(). > [1, fn() unit].iter().",
            "TreeMap().insert(1, 2). < TreeMap().insert(1, 3).",
            "TreeSet().insert(2)..insert(1). <= TreeSet().insert(1)..insert(2).",
            "Deque() < Deque().push_back(0).",
        ] {
            let result =
                submit(&mut session, input).unwrap_or_else(|err| panic!("{input}: {err:?}"));
            assert_eq!(
                result.as_deref(),
                Some(&Value::Prim(Prim::Bool(true))),
                "{input}"
            );
        }
        for input in [
            "let Bad = fn() { let cmp = fn(_) 0; }; Bad() < Bad()",
            "cmp.min_by(1, 2, fn(_, _) true).",
        ] {
            let errors = expect_diagnostics(&mut session, input);
            assert!(errors[0].message.contains("Ordering"), "{errors:?}");
        }
    }

    #[test]
    fn standard_struct_equality_reports_comparison_errors() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        submit(&mut session, "import std.opt.Option").unwrap();
        submit(&mut session, "import std.res.Result").unwrap();
        for input in [
            r#""x" != 'x'"#,
            "[] == unit",
            "(unit,) != [unit]",
            "Option.some(unit). == Result.err(unit).",
            "Result.err(unit). != Option.some(unit).",
            "[1] == [1u]",
            "(1,) != (1u,)",
            "Option.some(1). == Option.some(1u).",
            "Result.err(1). != Result.err(1u).",
        ] {
            let errors = expect_diagnostics(&mut session, input);
            assert!(
                errors[0].message.contains("did not match"),
                "{input}: {errors:?}"
            );
        }
    }

    #[test]
    fn string_and_array_arithmetic_aliases() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        for input in [
            r#"let "a🦀🦀" = "a" + "🦀" * 2u; 42"#,
            r#"let "ab" = "a".add("b").; let "" = "ab".mul(-1).; 42"#,
            "let [1, unit, 2, unit, 2] = [1] + [unit, 2] * 2; 42",
            "let [1, 2] = [1].add([2]).; let [] = [1].mul(0u).; 42",
        ] {
            assert_result(&mut session, input, 42);
        }

        for input in [r#""a" + 'b'"#, r#""a" * 2.0"#, "[1] + unit", "[1] * 2.0"] {
            let errors = expect_diagnostics(&mut session, input);
            assert!(
                errors[0].message.contains("did not match"),
                "{input}: {errors:?}"
            );
        }
    }

    #[test]
    fn strings_order_lexicographically() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        for (input, expected) in [
            (r#""" < "a""#, true),
            (r#""ab" < "abc""#, true),
            (r#""a🦀" < "b""#, true),
            (r#""é" < "🦀""#, true),
            (r#""é" < "é""#, false),
            (r#""é" <= "é""#, true),
            (r#""é" > "é""#, false),
            (r#""é" >= "é""#, true),
            (r#""🦀" <= "é""#, false),
            (r#""🦀" > "é""#, true),
            (r#""é" >= "🦀""#, false),
            (r#""é".lt("🦀")."#, true),
        ] {
            let result =
                submit(&mut session, input).unwrap_or_else(|err| panic!("{input}: {err:?}"));
            assert_eq!(
                result.as_deref(),
                Some(&Value::Prim(Prim::Bool(expected))),
                "{input}"
            );
        }

        let errors = expect_diagnostics(&mut session, r#""a" < 'b'"#);
        assert!(errors[0].message.contains("did not match"), "{errors:?}");
    }

    #[test]
    fn primitive_to_str_returns_a_regular_str() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        submit(&mut session, "import std.str.Str").unwrap();
        assert_result(
            &mut session,
            r#"let str = unit;
               let render = '🦀'.to_str;
               let Str() as text = render()..concat(42u.to_str().).;
               case (text, -42.to_str()., 2.5.to_str()., true.to_str()., unit.to_str()., '\n'.to_str().) {
                   ("🦀42", "-42", "2.5", "true", "unit", "\n") => 42
               }"#,
            42,
        );
    }

    #[test]
    fn primitive_fallible_methods_return_regular_options() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        assert_result(&mut session, "40.checked_add(2)..unwrap().", 42);
        submit(&mut session, "import std.opt.{ Option, Some, None }").unwrap();
        for (expression, expected) in [
            ("40.checked_add(2).", "Option(Some(42))"),
            ("-40.checked_sub(2).", "Option(Some(-42))"),
            ("-21.checked_mul(2).", "Option(Some(-42))"),
            ("-85.checked_div(2).", "Option(Some(-42))"),
            ("40u.checked_add(2u).", "Option(Some(42u))"),
            ("44u.checked_sub(2u).", "Option(Some(42u))"),
            ("21u.checked_mul(2u).", "Option(Some(42u))"),
            ("85u.checked_div(2u).", "Option(Some(42u))"),
            ("9223372036854775807.checked_add(1).", "Option(None())"),
            (
                "(-9223372036854775807 - 1).checked_sub(1).",
                "Option(None())",
            ),
            ("9223372036854775807.checked_mul(2).", "Option(None())"),
            (
                "(-9223372036854775807 - 1).checked_div(-1).",
                "Option(None())",
            ),
            ("1.checked_div(0).", "Option(None())"),
            ("18446744073709551615u.checked_add(1u).", "Option(None())"),
            ("0u.checked_sub(1u).", "Option(None())"),
            ("18446744073709551615u.checked_mul(2u).", "Option(None())"),
            ("1u.checked_div(0u).", "Option(None())"),
            ("'1'.to_digit(2).", "Option(Some(1u))"),
            ("'F'.to_digit(16u).", "Option(Some(15u))"),
            ("'z'.to_digit(36).", "Option(Some(35u))"),
            ("'z'.to_digit(35).", "Option(None())"),
            ("'８'.to_digit(10).", "Option(None())"),
        ] {
            assert_result(
                &mut session,
                &format!(
                    "let some = unit; let none = unit; case {expression} {{ {expected} => 42 }}"
                ),
                42,
            );
        }
    }

    #[test]
    fn invalid_radix_is_rejected_only_when_forced() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        for radix in ["-1", "37u", "18446744073709551615u"] {
            assert_result(
                &mut session,
                &format!("let pending = '1'.to_digit({radix}); 42"),
                42,
            );
            let errors = expect_diagnostics(&mut session, &format!("'1'.to_digit({radix})."));
            assert_eq!(
                errors[0].message,
                "Expected radix for `to_digit` to be in 2..=36"
            );
        }
    }

    #[test]
    fn primitive_method_implementation_is_private() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        for name in ["int_methods", "__prim_add"] {
            let errors = expect_diagnostics(&mut session, name);
            assert_eq!(errors[0].message, format!("Variable `{name}` not found"));
        }
        let errors = expect_diagnostics(&mut session, "import std.prim");
        assert_eq!(
            errors[0].message,
            "Module `std/mod.eel` does not export `prim`"
        );
    }

    #[test]
    fn test_session_persists_bindings_and_last_successful_expression() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        expect_diagnostics(&mut session, "it");
        assert!(submit(&mut session, "let x = 40").unwrap().is_none());
        assert_result(&mut session, "x + 2", 42);
        assert!(submit(&mut session, "let x = x + 1").unwrap().is_none());
        for input in ["let x = 9223372036854775808", "let x =", "let x = 1 / 0"] {
            expect_diagnostics(&mut session, input);
        }
        assert_result(&mut session, "x + it", 83);
    }

    #[test]
    fn test_session_commits_fixity_only_after_successful_binding() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        assert!(submit(&mut session, "let opr 1 sub = -").unwrap().is_none());
        expect_diagnostics(&mut session, "let sub = missing");
        assert_result(&mut session, "10 sub 3 sub 2", 9);
        assert!(submit(&mut session, "let sub = -").unwrap().is_none());
        assert_result(&mut session, "10 sub 3 sub 2", 5);
    }

    #[test]
    fn test_session_distinguishes_braced_fn_bindings_from_continuations() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        assert_result(&mut session, "7", 7);
        assert!(
            submit(&mut session, "let double = fn(n) { n * 2 }")
                .unwrap()
                .is_none()
        );
        assert_result(&mut session, "it", 7);
        assert_result(&mut session, "double(21).", 42);
        assert_result(
            &mut session,
            "let local = fn(n) { n * 2 };\n{ (local)(21). }",
            42,
        );
        assert_result(
            &mut session,
            "let opl 1 sub = fn(a, b) { a - b };\n(10 sub 3) sub 2",
            5,
        );
        expect_diagnostics(&mut session, "sub");
    }

    #[test]
    fn test_failed_grouped_import_leaves_repl_bindings_unchanged() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        assert_result(&mut session, "42", 42);
        expect_diagnostics(&mut session, "import std.io.{ Io, missing }");
        expect_diagnostics(&mut session, "Io");
        assert_result(&mut session, "it", 42);
    }

    #[test]
    fn test_repl_pattern_bindings_commit_together() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        assert_result(&mut session, "42", 42);
        submit(&mut session, "let (x, opr 1 sub) = (20, -)").unwrap();
        for input in [
            "let (x, sub, fresh, 0) = (1, +, 2, 1)",
            "let (x, sub, fresh, opr 1 bad) = (1, +, 2, 0)",
        ] {
            expect_diagnostics(&mut session, input);
        }
        expect_diagnostics(&mut session, "fresh");
        assert_result(&mut session, "it", 42);
        assert_result(&mut session, "x sub 3 sub 2", 19);
    }

    #[test]
    fn test_session_installs_recursive_group_without_replacing_it() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        assert_result(&mut session, "42", 42);

        let group = "let {
            first = fn() { 10 sub 3 sub 2 };
            T = #(n) n if { n == first(). };
            opr 2 sub = fn(a, b) { a - b }
        }";
        assert!(submit(&mut session, group).unwrap().is_none());
        assert_result(&mut session, "it", 42);
        assert_result(&mut session, "first().", 9);
        assert_result(&mut session, "T(9)", 9);
        assert_result(&mut session, "10 sub 3 sub 2", 9);
    }

    #[test]
    fn test_invalid_recursive_group_leaves_session_unchanged() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        submit(&mut session, "let opr 2 sub = -").unwrap();
        assert_result(&mut session, "42", 42);

        for group in [
            "let { opl 2 sub = fn(a, b) { a + b } fresh = fn() 0 sub = fn() 0 }",
            "let { opl 2 sub = fn(a, b) { a + b } fresh = fn() 0 bad = 0 }",
            "let { opl 2 sub = fn(a, b) { a + b }; fresh = #(x) x; opl 2 bad = #(x) x }",
        ] {
            expect_diagnostics(&mut session, group);
        }

        expect_diagnostics(&mut session, "fresh");
        assert_result(&mut session, "it", 42);
        assert_result(&mut session, "10 sub 3 sub 2", 9);
    }

    #[test]
    fn test_recursive_let_with_continuation_is_local_in_repl() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        assert_result(&mut session, "let { local = fn() 42 } local().", 42);
        expect_diagnostics(&mut session, "local");
        submit(&mut session, "let x = let { f = fn() 42 }").unwrap();
        assert_result(&mut session, "case x { unit => 42 }", 42);
    }

    #[test]
    fn test_implicit_it_shadows_explicit_fixity() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        assert!(submit(&mut session, "let opr 1 it = -").unwrap().is_none());
        assert!(submit(&mut session, "-").unwrap().is_some());
        assert_result(&mut session, "10 it 3 it 2", 5);
    }

    #[test]
    fn case_matches_the_captured_constructor_across_redefinitions() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        let definition = "let F = fn(x) { x }";
        submit(&mut session, definition).unwrap();
        submit(&mut session, "let alias = F").unwrap();
        submit(
            &mut session,
            "let G = fn(x) { case x { F(y) => y, _ => 0 } }",
        )
        .unwrap();
        submit(&mut session, definition).unwrap();
        assert_result(&mut session, "G(F(42)).", 0);
        assert_result(&mut session, "G(alias(42)).", 42);
    }

    #[test]
    fn case_matches_strings_using_the_imported_constructor() {
        let (output, diagnostics) = run_with_input(
            "import std.str.Str\ncase \"Alice\" { Str() as a => a.len()., x => x }\n",
            false,
        );
        assert!(diagnostics.is_empty(), "{diagnostics}");
        assert_eq!(output, "5u\n");
    }

    #[test]
    fn identical_redefinitions_keep_distinct_source_locations() {
        let (output, diagnostics) = run_with_input(
            "let F = fn() { missing };\nlet old = F;\nlet F = fn() { missing };\nold().\nF().\n",
            false,
        );
        assert!(output.is_empty(), "{output}");
        for source in ["<repl:1>:1:16", "<repl:3>:1:16"] {
            assert!(diagnostics.contains(source), "{diagnostics}");
        }
    }

    #[test]
    fn test_session_keeps_lexical_bindings_and_source_locations() {
        let arena = Arena::new();
        let mut session = new_session(&arena);
        assert_result(&mut session, "40", 40);
        submit(&mut session, "let old = fn() { it + 2 }").unwrap();
        assert_result(&mut session, "0", 0);
        assert_result(&mut session, "old().", 42);

        submit(&mut session, "let bad = fn() { missing }").unwrap();
        let errors = expect_diagnostics(&mut session, "bad().");
        let mut output = Vec::new();
        session
            .sources
            .write_diagnostics(errors, &mut output)
            .unwrap();
        let output = String::from_utf8(output).unwrap();
        assert!(output.contains("<repl:5>:1:18"), "{output}");
    }
}
