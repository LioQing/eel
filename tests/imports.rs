use std::{fs, io::Write, path::PathBuf, process::Stdio};

mod common;
use common::{SourceFile, assert_exit, assert_failure, assert_success, cli};

struct Project(PathBuf);

impl Project {
    fn new() -> Self {
        let unique = SourceFile::new("");
        let path = unique.0.with_extension("project");
        fs::create_dir(&path).unwrap();
        Self(path)
    }

    fn write(&self, path: &str, text: &str) {
        let path = self.0.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    fn run(&self, entry: &str) -> std::process::Output {
        self.run_with_args(entry, &[])
    }

    fn run_with_args(&self, entry: &str, args: &[&str]) -> std::process::Output {
        cli().args(args).arg(self.0.join(entry)).output().unwrap()
    }

    fn repl(&self, input: &str) -> std::process::Output {
        self.repl_with_args(input, &[])
    }

    fn repl_with_args(&self, input: &str, args: &[&str]) -> std::process::Output {
        let mut child = cli()
            .args(args)
            .current_dir(&self.0)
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
}

#[test]
fn bundled_io_is_available_by_default_without_global_exports() {
    let project = Project::new();
    project.write("main.eel", "io.print(42).");
    assert_success(&project.run("main.eel"), "42\n", "");
    assert_success(&project.repl("io.print(42).\n"), "42\nunit\n", "");

    for name in ["print", "Io", "bind", "Print"] {
        project.write("main.eel", name);
        assert_failure(
            &project.run("main.eel"),
            &format!("Variable `{name}` not found"),
        );
    }
}

#[test]
fn prelude_imports_operators_but_not_the_ops_namespace() {
    let project = Project::new();
    project.write("main.eel", "2 + 4 * 10");
    assert_exit(&project.run("main.eel"), 42, "", "");
    assert_success(&project.repl("2 + 4 * 10\n"), "42\n", "");

    project.write("main.eel", "ops");
    assert_failure(&project.run("main.eel"), "Variable `ops` not found");

    project.write(
        "main.eel",
        "import std.ops\nlet add = ops.+\ncase +(40, 2) { add(a, b) => a.add(b). }",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn imported_modules_have_their_own_private_prelude() {
    let project = Project::new();
    project.write("library/mod.eel", "import producer\nunit");
    project.write(
        "library/producer.eel",
        "let plan = io.print(2 + 4 * 10).\nunit",
    );
    project.write("main.eel", "import library.producer.plan\nplan");
    assert_success(&project.run("main.eel"), "42\n", "");
    assert_success(
        &project.repl("let io = 0\nimport library.producer.plan\nplan\n"),
        "42\nunit\n",
        "",
    );

    for flag in ["--no-prelude", "--no-std"] {
        assert_failure(
            &project.run_with_args("main.eel", &[flag]),
            "Variable `io` not found",
        );
    }

    project.write("main.eel", "import library.producer.io\nunit");
    assert_failure(&project.run("main.eel"), "Module does not export `io`");
    project.write("main.eel", "import library.producer\nproducer.io");
    assert_failure(&project.run("main.eel"), "Struct has no field `io`");

    project.write(
        "library/producer.eel",
        "import std.io\nimport std.ops.{ +, * }\nlet plan = io.print(2 + 4 * 10).\nunit",
    );
    project.write("main.eel", "import library.producer.plan\nplan");
    assert_success(
        &project.run_with_args("main.eel", &["--no-prelude"]),
        "42\n",
        "",
    );
}

#[test]
fn explicit_imports_shadow_prelude_bindings_and_fixity_in_modules() {
    let project = Project::new();
    project.write("io.eel", "let two = 2\nunit");
    project.write("custom.eel", "let { opl 90 + = fn(a, b) a.add(b). }\nunit");
    project.write(
        "library.eel",
        "import io\nimport custom.+\nlet result = (io.two + 4 * 7)\nunit",
    );
    project.write("main.eel", "import library.result\nresult");
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn operators_can_be_imported_without_the_prelude() {
    let project = Project::new();
    let flags = ["--no-prelude"];
    project.write("main.eel", "2 + 4 * 10");
    assert_failure(
        &project.run_with_args("main.eel", &flags),
        "Variable `*` not found",
    );

    project.write("main.eel", "import std.ops.{ +, * }\n2 + 4 * 10");
    assert_exit(&project.run_with_args("main.eel", &flags), 42, "", "");
    assert_success(
        &project.repl_with_args(
            "import std.ops.{ +, *, not }\n2 + 4 * 10\nnot(false).\n",
            &flags,
        ),
        "42\ntrue\n",
        "",
    );

    project.write("main.eel", "import std.ops\nops.+(40, 2).");
    assert_exit(&project.run_with_args("main.eel", &flags), 42, "", "");
}

#[test]
fn explicit_std_imports_and_the_prelude_share_constructor_identity() {
    let project = Project::new();
    project.write(
        "producer.eel",
        "import std.io.print\nlet plan = print(42).\nunit",
    );
    let source = "import producer.plan\nlet (Io, Print) = (io.Io, io.Print)\ncase plan { Io(Print(x)) => x }";
    project.write("main.eel", source);
    assert_exit(&project.run("main.eel"), 42, "", "");

    assert_success(
        &project.repl("import std.io.{Io, Print, print}\ncase print(42). { Io(Print(x)) => x }\n"),
        "42\n",
        "",
    );
}

#[test]
fn a_file_copy_of_std_io_does_not_supply_io_constructors() {
    let project = Project::new();
    project.write("local/mod.eel", "import io\nunit");
    project.write("local/io.eel", include_str!("../src/std/io.eel"));
    project.write("main.eel", "import local.io.Print\nio.Io(Print(42))");
    assert_failure(&project.run("main.eel"), "did not match value Print(");
}

#[test]
fn no_prelude_requires_an_explicit_std_import_in_files_and_the_repl() {
    let project = Project::new();
    project.write("main.eel", "io.print(42).");
    assert_failure(
        &project.run_with_args("main.eel", &["--no-prelude"]),
        "Variable `io` not found",
    );

    project.write("main.eel", "import std.io\nio.print(42).");
    assert_success(
        &project.run_with_args("main.eel", &["--no-prelude"]),
        "42\n",
        "",
    );
    assert_failure(
        &project.run_with_args("main.eel", &["--no-std", "--no-prelude"]),
        "bundled standard library is disabled (--no-std)",
    );

    let output = project.repl_with_args(
        "io\nimport std.io.{ print, return, }\nlet x <- return(42). print(x).\n",
        &["--no-prelude"],
    );
    assert!(output.status.success(), "{output:?}");
    assert_eq!(output.stdout, b"42\nunit\n");
    let stderr = String::from_utf8(output.stderr).unwrap();
    assert!(stderr.contains("Variable `io` not found"), "{stderr}");
}

#[test]
fn no_std_disables_the_prelude_and_bundled_imports_but_not_file_imports() {
    let project = Project::new();
    project.write("local/effects.eel", "let answer = 40\nunit");
    project.write("local/mod.eel", "import effects\nunit");
    project.write("main.eel", "import local.effects.answer\nanswer.add(2).");
    assert_exit(
        &project.run_with_args("main.eel", &["--no-std"]),
        42,
        "",
        "",
    );

    project.write("main.eel", "io.print(99).");
    assert_failure(
        &project.run_with_args("main.eel", &["--no-std"]),
        "Variable `io` not found",
    );

    project.write("main.eel", "import std.io.print\nunit");
    assert_failure(
        &project.run_with_args("main.eel", &["--no-std"]),
        "bundled standard library is disabled (--no-std)",
    );

    project.write("main.eel", "import std.ops.+\n40 + 2");
    assert_failure(
        &project.run_with_args("main.eel", &["--no-std"]),
        "bundled standard library is disabled (--no-std)",
    );

    let output = project.repl_with_args(
        "io\nimport std.io\nimport local.effects.answer\nanswer + 2\nanswer.add(2).\n",
        &["--no-std"],
    );
    assert!(output.status.success(), "{output:?}");
    assert_eq!(output.stdout, b"42\n");
    let stderr = String::from_utf8(output.stderr).unwrap();
    assert!(stderr.contains("Variable `io` not found"), "{stderr}");
    assert!(stderr.contains("Variable `+` not found"), "{stderr}");
    assert!(
        stderr.contains("bundled standard library is disabled"),
        "{stderr}"
    );
}

#[test]
fn unknown_bundled_module_does_not_fall_back_to_the_filesystem() {
    let project = Project::new();
    project.write("std/mod.eel", "import unknown\nunit");
    project.write("std/unknown.eel", "42");
    project.write("main.eel", "import std.unknown\nunit");
    assert_failure(&project.run("main.eel"), "Module does not export `unknown`");
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn namespaces_keep_fields_and_a_result_while_symbol_imports_skip_the_result() {
    let project = Project::new();
    project.write(
        "list_🦀.eel",
        "import std.ops.+\n\
          let nil = fn() unit\n\
         let length = fn(xs) case xs { nil() => 0 }\n\
         length(nil()). + 42",
    );
    project.write(
        "main.eel",
        "import list_🦀\n\
         list_🦀.length(list_🦀.nil()). + list_🦀.",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");

    project.write("list_🦀.eel", "let value = 42\n1.div(0).");
    project.write("main.eel", "import list_🦀.value\nvalue");
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn directory_modules_share_constructors_across_field_and_dotted_access() {
    let project = Project::new();
    project.write("nested/mod.eel", "import list\nimport producer\nunit");
    project.write(
        "nested/list.eel",
        "let nil = fn() unit\nlet length = fn(xs) case xs { nil() => 42 }\nunit",
    );
    project.write(
        "nested/producer.eel",
        "import list.nil\nlet make = fn() nil()\nunit",
    );
    project.write(
        "main.eel",
        "import nested.producer.make\n\
         import nested\n\
         let list = nested.list\n\
         list.length(make().).",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn dotted_imports_traverse_only_exposed_submodules() {
    let project = Project::new();
    project.write("outer/mod.eel", "import inner\nunit");
    project.write("outer/inner/mod.eel", "import public\nunit");
    project.write("outer/inner/public.eel", "let answer = 42\nunit");
    project.write("outer/inner/private.eel", "let answer = 43\nunit");
    project.write("main.eel", "import outer.inner.public\npublic.answer");
    assert_exit(&project.run("main.eel"), 42, "", "");

    project.write("main.eel", "import outer.inner.private.answer\nanswer");
    assert_failure(
        &project.run("main.eel"),
        "Module has no submodule `private`",
    );
    project.write("main.eel", "import outer\nouter.inner.private.answer");
    assert_failure(&project.run("main.eel"), "Struct has no field `private`");

    project.write("main.eel", "import outer.inner.public\nouter");
    assert_failure(&project.run("main.eel"), "Variable `outer` not found");

    project.write("consumer/mod.eel", "import outer.inner.public\nunit");
    project.write("consumer/outer/mod.eel", "import inner\nunit");
    project.write("consumer/outer/inner/mod.eel", "import public\nunit");
    project.write("consumer/outer/inner/public.eel", "let answer = 44\nunit");
    project.write("main.eel", "import consumer.public.answer\nanswer");
    assert_exit(&project.run("main.eel"), 44, "", "");
    project.write("main.eel", "import consumer.outer\nunit");
    assert_failure(&project.run("main.eel"), "Module does not export `outer`");
}

#[test]
fn directory_lookup_requires_mod_eel_and_rejects_ambiguous_names() {
    let project = Project::new();
    project.write("library/child.eel", "let answer = 42\nunit");
    project.write("main.eel", "import library.child.answer\nanswer");
    let output = project.run("main.eel");
    assert_failure(&output, "Module `library` not found");
    assert!(String::from_utf8_lossy(&output.stderr).contains("mod.eel"));

    project.write("library/mod.eel", "import child\nunit");
    assert_exit(&project.run("main.eel"), 42, "", "");

    project.write("library.eel", "unit");
    assert_failure(&project.run("main.eel"), "Ambiguous module `library`");
}

#[test]
fn modules_do_not_capture_callers_or_run_io_on_import() {
    let project = Project::new();
    project.write("isolated.eel", "let value = secret\nunit");
    project.write(
        "main.eel",
        "import isolated.value\nlet secret = 42\nvalue + secret",
    );
    let output = project.run("main.eel");
    assert_failure(&output, "Variable `secret` not found");
    assert!(String::from_utf8_lossy(&output.stderr).contains("isolated.eel:1:13"));

    project.write(
        "action.eel",
        "import std.io.print\nlet value = 42\nprint(value).",
    );
    project.write("main.eel", "import action.value\nvalue");
    assert_exit(&project.run("main.eel"), 42, "", "");
    project.write("main.eel", "import action\naction.");
    assert_success(&project.run("main.eel"), "42\n", "");
}

#[test]
fn imports_inherit_fixity_in_files_modules_and_the_repl() {
    let project = Project::new();
    project.write(
        "ops.eel",
        "import std.ops.{ -, / }\nlet (opr 75 sub, two) = (-, 2)\nlet { opl 60 div = fn(a, b) { a / b } }\nunit",
    );
    project.write(
        "library.eel",
        "import std.ops.+\nimport ops.{ sub, two, div }\nlet result = (40 + 10 sub 3 sub two div 2)\nunit",
    );
    project.write(
        "main.eel",
        "import ops.{ sub, two, div }\nimport library.result\n\
         if result == 24 { (40 + 10 sub 3 sub two div 2) + 18 } else { 0 }",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");

    assert_success(
        &project.repl(
            "import ops.{ sub, two, div }\n40 + 10 sub 3 sub two div 2\n\
             let sub = -\n10 sub 3 sub two\n",
        ),
        "24\n5\n",
        "",
    );
}

#[test]
fn only_top_level_let_bindings_can_be_imported_as_symbols() {
    let project = Project::new();
    project.write(
        "m.eel",
        "import std.io.{ print, return }\n\
         let io_print = print(1).\n\
         { let hidden = 42 hidden }",
    );
    project.write(
        "main.eel",
        "import std.io.return\n\
         import m.io_print let io_next = io_print.bind(fn(_) { return(42). }).\nio_next",
    );
    assert_exit(&project.run("main.eel"), 42, "1\n", "");

    for (path, message) in [
        ("m.io_print.bind", "Module has no submodule `io_print`"),
        ("m.io_print.{ bind }", "Module has no submodule `io_print`"),
        ("m.hidden", "Module does not export `hidden`"),
        ("m.print", "Module does not export `print`"),
    ] {
        project.write("main.eel", &format!("import {path}\nunit"));
        assert_failure(&project.run("main.eel"), message);
    }
}

#[test]
fn imports_are_checked_statically_and_only_allowed_before_the_body() {
    let project = Project::new();
    project.write("m.eel", "let value = 42\nunit");
    for source in [
        "let m = import m\nunit",
        "let x = 42\nimport m.value\nx",
        "if false { import m.value } else { 42 }",
        "let never_called = fn() { import m.value }\nunit",
        "import m.{}\nunit",
        "import m.{ value,, }\nunit",
        "import m.value.",
        "import m.value(42).",
    ] {
        project.write("main.eel", source);
        assert_failure(&project.run("main.eel"), "Parsing failed");
    }
    project.write("main.eel", "import missing\nio.print(42).");
    assert_failure(&project.run("main.eel"), "Module `missing` not found");
    project.write("main.eel", "import m.{ value, missing }\nio.print(value).");
    assert_failure(&project.run("main.eel"), "Module does not export `missing`");
}

#[test]
fn imported_modules_require_an_expression_body() {
    let project = Project::new();
    project.write("main.eel", "import m\nunit");
    project.write("child.eel", "unit");

    for body in [
        "",
        "import child",
        "let value = 42",
        "let { f = fn() unit }",
    ] {
        project.write("m.eel", body);
        let output = project.run("main.eel");
        assert_failure(&output, "found end of input");
        assert!(String::from_utf8_lossy(&output.stderr).contains("Imported here"));
    }
}

#[test]
fn import_errors_point_to_the_correct_file() {
    let project = Project::new();
    project.write("main.eel", "import bad\nunit");
    let missing = project.run("main.eel");
    assert_failure(&missing, "Module `bad` not found");
    assert!(String::from_utf8_lossy(&missing.stderr).contains("main.eel:1:1"));

    project.write("bad.eel", "let x =");
    let malformed = project.run("main.eel");
    assert_failure(&malformed, "Imported here");
    assert!(String::from_utf8_lossy(&malformed.stderr).contains("bad.eel:1:8"));

    project.write("bad.eel", "9223372036854775808");
    let invalid = project.run("main.eel");
    assert_failure(&invalid, "Invalid integer literal");
    assert!(String::from_utf8_lossy(&invalid.stderr).contains("bad.eel:1:1"));
}

#[test]
fn import_requires_an_unquoted_module_name() {
    for source in ["import", "import ./path", "import ../path"] {
        assert_failure(&SourceFile::new(source).run(), "Parsing failed");
    }
    for source in [
        r#"import "path.eel""#,
        "import sub/path",
        r"import sub\path",
        "import C:somewhere",
    ] {
        assert_failure(&SourceFile::new(source).run(), "Invalid module name");
    }
}

#[test]
fn import_is_reserved_and_mod_is_an_identifier() {
    assert_failure(
        &SourceFile::new("let import = 42\nimport").run(),
        "Parsing failed",
    );
    assert_exit(&SourceFile::new("let mod = 42\nmod").run(), 42, "", "");
}

#[test]
fn circular_imports_are_rejected_before_the_program_runs() {
    let project = Project::new();
    project.write("a.eel", "import b\nlet value = 42\nunit");
    project.write("b.eel", "import a\nunit");
    project.write("main.eel", "import a\nio.print(42).");
    assert_failure(&project.run("main.eel"), "Circular module import");
}

#[test]
fn repl_keeps_imports_for_later_submissions_and_io_actions() {
    let project = Project::new();
    project.write(
        "first.eel",
        "let nil = fn() unit\nlet value = fn(xs) case xs { nil() => 20 }\nunit",
    );
    project.write("second.eel", "let value = 22\nunit");
    let output = project.repl(
        "import first\n\
         let xs = first.nil()\n\
         import second.value\n\
         let x <- io.return(first.value(xs).). io.return(x + value).\n\
         first.value(xs). + it\n",
    );
    assert_success(&output, "42\n62\n", "");
}
