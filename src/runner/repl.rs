use std::{
    io::{self, BufRead, Write},
    rc::Rc,
};

use chumsky::prelude::*;
use typed_arena::Arena;

use crate::lang::{
    declare::{Env, LetItem, OpSpec, ReplItem, Spanned, Value},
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

        match session.submit(code, &mut output, &mut diagnostics) {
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
            next_input: 1,
            env,
            specs,
        })
    }

    /// Runs any action returned by an expression before updating `it`.
    fn submit(
        &mut self,
        input: String,
        output: impl Write,
        diagnostics: impl Write,
    ) -> Result<Option<Rc<Value<'src>>>, SubmitError> {
        let name = format!("<repl:{}>", self.next_input);
        self.next_input += 1;
        let source = self.sources.add(name, SourceOrigin::Repl, input);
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
                    output,
                    diagnostics,
                ) {
                    Ok(value) => Rc::new(value),
                    Err(ActionError::Diagnostic(error)) => {
                        return Err(SubmitError::Diagnostics(vec![error]));
                    }
                    Err(ActionError::Output(error)) => return Err(SubmitError::Output(error)),
                };

                env.insert_mut("it", Rc::clone(&value));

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
    use crate::lang::declare::Prim;

    fn new_session(arena: &Arena<String>) -> Session<'_> {
        Session::new(arena, io::sink()).unwrap()
    }

    fn submit<'src>(
        session: &mut Session<'src>,
        input: &str,
    ) -> Result<Option<Rc<Value<'src>>>, SubmitError> {
        session.submit(input.into(), io::sink(), io::sink())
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
        let (output, diagnostics) =
            run_with_input("io.print(1)..bind(fn(_) { io.eprint(2). }).\n", false);
        assert_eq!(output, "1\nunit\n");
        assert_eq!(diagnostics, "2\n");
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

    fn assert_result(session: &mut Session<'_>, input: &str, expected: i64) {
        let result = submit(session, input).unwrap();
        assert_eq!(result.as_deref(), Some(&Value::Prim(Prim::Int(expected))));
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
               let text @ Str() = render()..concat(42u.to_str().).;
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
        assert_eq!(errors[0].message, "Module does not export `prim`");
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
        expect_diagnostics(&mut session, "import std.io.{ print, missing }");
        expect_diagnostics(&mut session, "print");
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
        expect_diagnostics(&mut session, "let x = let { f = fn() 42 }");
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
    fn case_matches_strings_using_the_prelude_namespace() {
        let (output, diagnostics) = run_with_input(
            "case \"Alice\" { a @ str.Str() => a.len()., x => x }\n",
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
