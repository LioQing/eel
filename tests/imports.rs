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
        cli().arg(self.0.join(entry)).output().unwrap()
    }

    fn repl(&self, input: &str) -> std::process::Output {
        let mut child = cli()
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
fn bundled_io_requires_an_explicit_import() {
    let project = Project::new();
    project.write("main.eel", "import std.io\nio.Io.println(42).");
    assert_success(&project.run("main.eel"), "42\n", "");
    assert_success(
        &project.repl("import std.io\nio.Io.println(42).\n"),
        "42\nunit\n",
        "",
    );

    for name in ["io", "print", "Io", "bind", "Return"] {
        project.write("main.eel", name);
        assert_failure(
            &project.run("main.eel"),
            &format!("Variable `{name}` not found"),
        );
    }
}

#[test]
fn prelude_imports_only_infix_operators_and_formatting() {
    let project = Project::new();
    project.write(
        "main.eel",
        r#"case [($"eel {2 + 4 * 10}", 42)] { [("eel 42", n)] => n }"#,
    );
    assert_exit(&project.run("main.eel"), 42, "", "");
    assert_success(&project.repl("$\"eel {2 + 4 * 10}\"\n"), "\"eel 42\"\n", "");

    for name in ["array", "fmt", "ops", "str", "tuple", "not", "complement"] {
        project.write("main.eel", name);
        assert_failure(
            &project.run("main.eel"),
            &format!("Variable `{name}` not found"),
        );
    }

    project.write(
        "main.eel",
        "import std.ops\nlet add = ops.+;\ncase +(40, 2) { add(a, b) => a.add(b). }",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn imported_modules_have_their_own_private_prelude() {
    let project = Project::new();
    project.write("library/mod.eel", "import producer\nunit");
    project.write("library/producer.eel", "let answer = 2 + 4 * 10;");
    project.write("main.eel", "import library.producer.answer\nanswer");
    assert_exit(&project.run("main.eel"), 42, "", "");
    assert_success(
        &project
            .repl("let { opl 90 + = fn(a, b) 0 }\n2 + 3\nimport library.producer.answer\nanswer\n"),
        "0\n42\n",
        "",
    );

    project.write("main.eel", "import library.producer.+\nunit");
    assert_failure(
        &project.run("main.eel"),
        "producer.eel` does not export `+`",
    );
    project.write("main.eel", "import library.producer\nproducer.+");
    let output = project.run("main.eel");
    assert_failure(&output, "producer.eel` has no field `+`");
    let diagnostics = String::from_utf8_lossy(&output.stderr);
    assert!(diagnostics.contains("producer.eel:1:1"), "{diagnostics}");
    assert!(diagnostics.contains("Module defined here"), "{diagnostics}");
}

#[test]
fn explicit_operator_imports_shadow_prelude_bindings_and_fixity_in_modules() {
    let project = Project::new();
    project.write("io.eel", "let two = 2;");
    project.write("custom.eel", "let { opl 90 + = fn(a, b) a.add(b). }");
    project.write(
        "library.eel",
        "import io\nimport custom.+\nlet result = (io.two + 4 * 7);",
    );
    project.write("main.eel", "import library.result\nresult");
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn operators_can_be_imported_explicitly() {
    let project = Project::new();
    project.write("main.eel", "import std.ops.{ +, * }\n2 + 4 * 10");
    assert_exit(&project.run("main.eel"), 42, "", "");
    assert_success(
        &project.repl(
            "import std.ops.{ +, *, not, complement }\n2 + 4 * 10\nnot(false).\ncomplement(0).\n",
        ),
        "42\ntrue\n-1\n",
        "",
    );

    project.write("main.eel", "import std.ops\nops.+(40, 2).");
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn explicit_std_imports_share_io_constructor_identity() {
    let project = Project::new();
    project.write(
        "producer.eel",
        "import std.io.Io\nlet plan = Io.return(42).;",
    );
    let source = "import producer.plan\nimport std.io\ncase plan { io.Io(io.Return(x)) => x }";
    project.write("main.eel", source);
    assert_exit(&project.run("main.eel"), 42, "", "");

    assert_success(
        &project.repl("import std.io.{ Io, Return }\ncase Io.return(42). { Io(Return(x)) => x }\n"),
        "42\n",
        "",
    );
}

#[test]
fn a_factory_must_be_accessed_through_its_constructor() {
    let project = Project::new();
    project.write("main.eel", "import std.str.from_iter\nunit");
    assert_failure(
        &project.run("main.eel"),
        "Module `std/str.eel` does not export `from_iter`",
    );
}

#[test]
fn a_file_copy_of_std_io_does_not_supply_io_constructors() {
    let project = Project::new();
    project.write("local/mod.eel", "import io\nunit");
    project.write("local/fmt.eel", "unit");
    project.write("local/io.eel", include_str!("../src/std/io.eel"));
    project.write(
        "main.eel",
        "import local.io.Return\nimport std.io.Io\nIo(Return(42))",
    );
    assert_failure(&project.run("main.eel"), "did not match value Return(");
}

#[test]
fn unknown_bundled_module_does_not_fall_back_to_the_filesystem() {
    let project = Project::new();
    project.write("std/mod.eel", "import unknown\nunit");
    project.write("std/unknown.eel", "42");
    project.write("main.eel", "import std.unknown\nunit");
    assert_failure(
        &project.run("main.eel"),
        "Module `std/mod.eel` does not export `unknown`",
    );
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn module_patterns_use_import_identity() {
    let project = Project::new();
    project.write("m.eel", "let x = 42;");
    project.write(
        "main.eel",
        "import m.{ ., . as alias }\ncase (alias, m) { (mod m, mod { x }) => x }",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn imported_modules_require_unit_tails_and_cannot_be_called_or_forced() {
    let project = Project::new();
    project.write("m.eel", "let value = 42;");
    project.write("main.eel", "import m.value\nvalue");
    assert_exit(&project.run("main.eel"), 42, "", "");
    for tail in ["42", "1.div(0).", "(fn() unit)()."] {
        project.write("m.eel", &format!("let value = 42; {tail}"));
        assert_failure(&project.run("main.eel"), "m.eel` must end with `unit`");
    }
    for (expr, expected) in [("io()", "a function"), ("io.", "a struct")] {
        project.write("main.eel", &format!("import std.io\n{expr}"));
        assert_failure(
            &project.run("main.eel"),
            &format!("Expected {expected}, but got module `std/io.eel`"),
        );
    }
}

#[test]
fn directory_modules_share_constructors_across_field_and_dotted_access() {
    let project = Project::new();
    project.write("nested/mod.eel", "import list\nimport producer");
    project.write(
        "nested/list.eel",
        "let nil = fn() unit;\nlet length = fn(xs) case xs { nil() => 42 };",
    );
    project.write(
        "nested/producer.eel",
        "import list.nil\nlet make = fn() nil();",
    );
    project.write(
        "main.eel",
        "import nested.producer.make\n\
         import nested\n\
         let list = nested.list;\n\
         list.length(make().).",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn dotted_imports_traverse_only_exposed_submodules() {
    let project = Project::new();
    project.write("outer/mod.eel", "import inner\nunit");
    project.write("outer/inner/mod.eel", "import public\nunit");
    project.write("outer/inner/public.eel", "let answer = 42;\nunit");
    project.write("outer/inner/private.eel", "let answer = 43;\nunit");
    project.write("main.eel", "import outer.inner.public\npublic.answer");
    assert_exit(&project.run("main.eel"), 42, "", "");

    project.write("main.eel", "import outer.inner.private.answer\nanswer");
    assert_failure(
        &project.run("main.eel"),
        "mod.eel` has no submodule `private`",
    );
    project.write("main.eel", "import outer\nouter.inner.private.answer");
    assert_failure(&project.run("main.eel"), "mod.eel` has no field `private`");

    project.write("main.eel", "import outer.inner.public\nouter");
    assert_failure(&project.run("main.eel"), "Variable `outer` not found");

    project.write("consumer/mod.eel", "import outer.inner.public\nunit");
    project.write("consumer/outer/mod.eel", "import inner\nunit");
    project.write("consumer/outer/inner/mod.eel", "import public\nunit");
    project.write("consumer/outer/inner/public.eel", "let answer = 44;\nunit");
    project.write("main.eel", "import consumer.public.answer\nanswer");
    assert_exit(&project.run("main.eel"), 44, "", "");
    project.write("main.eel", "import consumer.outer\nunit");
    assert_failure(&project.run("main.eel"), "mod.eel` does not export `outer`");
}

#[test]
fn grouped_imports_bind_the_namespace_and_symbols() {
    let project = Project::new();
    project.write("library/mod.eel", "import child\nunit");
    project.write("library/child.eel", "let self = 20;\nlet two = 2;\nunit");
    project.write(
        "main.eel",
        "import library.child.{ ., self, }\nchild.self + self + child.two",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");

    let imports = "import library.child.{ . as submod, self as submod_self }";
    let body = "submod.self + submod_self + submod.two";
    project.write("main.eel", &format!("{imports}\n{body}"));
    assert_exit(&project.run("main.eel"), 42, "", "");
    assert_success(&project.repl(&format!("{imports}\n{body}\n")), "42\n", "");
    for name in ["child", "self"] {
        project.write("main.eel", &format!("{imports}\n{name}"));
        assert_failure(
            &project.run("main.eel"),
            &format!("Variable `{name}` not found"),
        );
    }
}

#[test]
fn nested_import_groups_bind_members_relative_to_their_group() {
    let project = Project::new();
    project.write("library/mod.eel", "import child\nlet g = 2;\nunit");
    project.write("library/child/mod.eel", "import inner\nlet f = 20;\nunit");
    project.write(
        "library/child/inner.eel",
        "let value = 18;\nlet two = 2;\nunit",
    );
    project.write(
        "main.eel",
        "import library.{ child.{ ., f }, g }\nchild.f + f + g",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");

    assert_success(
        &project.repl(
            "import library.{ child.{ f as child_f, inner.{ . as nested } }, \
             child.inner.{ value as v }, g, }\n\
             child_f + v + nested.two + g\n",
        ),
        "42\n",
        "",
    );
}

#[test]
fn nested_import_groups_only_follow_exposed_submodules() {
    let project = Project::new();
    project.write("library/mod.eel", "let child = 42;\nunit");
    project.write("library/child.eel", "let f = 42;\nunit");
    project.write("main.eel", "import library.{ child.{ f } }\nf");
    assert_failure(
        &project.run("main.eel"),
        "mod.eel` has no submodule `child`",
    );
}

#[test]
fn grouped_namespace_aliases_are_exposed_and_follow_import_order() {
    let project = Project::new();
    project.write("public/library/mod.eel", "import child\nunit");
    project.write("public/library/child.eel", "let f = 42;\nunit");
    project.write(
        "public/mod.eel",
        "import library.{ child.{ . as submod, f as value } }\nunit",
    );
    project.write("main.eel", "import public.submod.f\nf");
    assert_exit(&project.run("main.eel"), 42, "", "");
    assert_success(
        &project.repl("import public\npublic.submod.f\nimport public.submod.f\nf\n"),
        "42\n42\n",
        "",
    );

    for (path, message) in [
        ("public.child.f", "mod.eel` has no submodule `child`"),
        ("public.value", "mod.eel` does not export `value`"),
    ] {
        project.write("main.eel", &format!("import {path}\nunit"));
        assert_failure(&project.run("main.eel"), message);
    }

    project.write("main.eel", "import public.submod.f\nf");
    project.write(
        "public/mod.eel",
        "import library.{ child.{ . as submod }, child.{ f as submod } }\nunit",
    );
    assert_failure(
        &project.run("main.eel"),
        "mod.eel` has no submodule `submod`",
    );
    project.write(
        "public/mod.eel",
        "import library.{ child.{ f as submod }, child.{ . as submod } }\nunit",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn qualified_template_tags_use_ordinary_namespace_lookup() {
    let project = Project::new();
    project.write("tags.eel", "let Tag = #(x) Int() as x;");
    project.write(
        "main.eel",
        "import tags\nlet T = #(y) Int() as y; case T { #tags.Tag => 42 }",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");

    let compare = "let T = #(y) Int() as y;
                   let A = #() #tags.Tag; let B = #() #T;
                   case A { #B => 42 }";
    project.write("main.eel", &format!("import tags\n{compare}"));
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn directory_lookup_requires_mod_eel_and_rejects_ambiguous_names() {
    let project = Project::new();
    project.write("library/child.eel", "let answer = 42;\nunit");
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
    project.write("isolated.eel", "let value = secret;\nunit");
    project.write(
        "main.eel",
        "import isolated.value\nlet secret = 42;\nvalue + secret",
    );
    let output = project.run("main.eel");
    assert_failure(&output, "Variable `secret` not found");
    assert!(String::from_utf8_lossy(&output.stderr).contains("isolated.eel:1:13"));

    project.write(
        "action.eel",
        "import std.io.Io\nlet value = 42;\nlet run = Io.println(value).;",
    );
    project.write("main.eel", "import action.value\nvalue");
    assert_exit(&project.run("main.eel"), 42, "", "");
    project.write("main.eel", "import action\naction.run");
    assert_success(&project.run("main.eel"), "42\n", "");
}

#[test]
fn imports_inherit_fixity_in_files_modules_and_the_repl() {
    let project = Project::new();
    project.write(
        "ops.eel",
        "import std.ops.{ -, / }\nlet (opr 75 sub, two) = (-, 2);\nlet { opl 60 div = fn(a, b) { a / b } }\nunit",
    );
    project.write(
        "library.eel",
        "import std.ops.+\nimport ops.{ sub as minus, two, div }\nlet result = (40 + 10 minus 3 minus two div 2);\nunit",
    );
    project.write(
        "main.eel",
        "import ops.{ sub, two, div }\nimport library.result\n\
         if result == 24 { (40 + 10 sub 3 sub two div 2) + 18 } else { 0 }",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");

    assert_success(
        &project.repl(
            "import ops.{ sub as minus, two, div }\n40 + 10 minus 3 minus two div 2\n\
             let minus = -\n10 minus 3 minus two\n",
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
        "import std.io.Io\n\
         let io_print = Io.println(1).;\n\
         let visible = { let hidden = 42; hidden };",
    );
    project.write(
        "main.eel",
        "import std.io.Io\n\
         import m.io_print let io_next = io_print.bind(fn(_) { Io.return(42). }).;\nio_next",
    );
    assert_exit(&project.run("main.eel"), 42, "1\n", "");

    for (path, message) in [
        ("m.io_print.bind", "m.eel` has no submodule `io_print`"),
        ("m.io_print.{ bind }", "m.eel` has no submodule `io_print`"),
        ("m.hidden", "m.eel` does not export `hidden`"),
        ("m.Io", "m.eel` does not export `Io`"),
    ] {
        project.write("main.eel", &format!("import {path}\nunit"));
        assert_failure(&project.run("main.eel"), message);
    }
}

#[test]
fn imports_accept_optional_semicolons() {
    let project = Project::new();
    project.write("child.eel", "let value = 20;\nunit");
    project.write(
        "m.eel",
        "import child;let first = 10;\nlet second = 12;\nlet third = child.value;\nunit",
    );
    project.write(
        "main.eel",
        "import m;import m.{ first };import m.second;first + second + m.third",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn imports_are_checked_statically_and_only_allowed_before_the_body() {
    let project = Project::new();
    project.write("m.eel", "let value = 42;\nunit");
    for source in [
        "let m = import m\nunit",
        "let x = 42\nimport m.value\nx",
        "if false { import m.value } else { 42 }",
        "let never_called = fn() { import m.value }\nunit",
        "import m.{}\nunit",
        "import m.{ value,, }\nunit",
        "import m.{ child.{} }\nunit",
        "import m.{ . as }\nunit",
        "import m.{ value as }\nunit",
        "import m.value.",
        "import m.value(42).",
        "import m;; unit",
    ] {
        project.write("main.eel", source);
        assert_failure(&project.run("main.eel"), "Parsing failed");
    }
    project.write("main.eel", "import missing\nio.Io.print(42).");
    assert_failure(&project.run("main.eel"), "Module `missing` not found");
    project.write(
        "main.eel",
        "import m.{ value, missing as alias }\nio.Io.print(value).",
    );
    assert_failure(&project.run("main.eel"), "m.eel` does not export `missing`");
}

#[test]
fn imported_modules_reject_empty_files_and_incomplete_bindings() {
    let project = Project::new();
    project.write("main.eel", "import m\nunit");

    for (body, expected) in [
        ("", "Expected a module body or import"),
        ("let value = 42", "found end of input"),
    ] {
        project.write("m.eel", body);
        let output = project.run("main.eel");
        assert_failure(&output, expected);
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
    for source in [
        "import",
        "import ./path",
        "import ../path",
        r#"import "path.eel""#,
    ] {
        assert_failure(&SourceFile::new(source).run(), "Parsing failed");
    }
    for source in ["import sub/path", r"import sub\path", "import C:somewhere"] {
        assert_failure(&SourceFile::new(source).run(), "Invalid module name");
    }
}

#[test]
fn import_is_reserved_and_mod_is_an_identifier() {
    assert_failure(
        &SourceFile::new("let import = 42\nimport").run(),
        "Parsing failed",
    );
    assert_exit(&SourceFile::new("let mod = 42;\nmod").run(), 42, "", "");
}

#[test]
fn namespaces_can_be_used_and_traversed_across_an_import_cycle() {
    let project = Project::new();
    project.write(
        "a.eel",
        "import b\nlet start = fn() b.finish().;\nlet value = 42;\nunit",
    );
    project.write("b.eel", "import a\nlet finish = fn() a.value;\nunit");
    project.write("main.eel", "import a.b.a.start\nstart().");
    assert_exit(&project.run("main.eel"), 42, "", "");
    assert_success(
        &project.repl("import a\nlet b = a.b\nb.finish().\n"),
        "42\n",
        "",
    );
}

#[test]
fn named_imports_in_a_cycle_preserve_fixity_and_constructor_identity() {
    let project = Project::new();
    project.write(
        "a.eel",
        "import b.{ finish, + }\n\
         let Token = fn(x) unit;\n\
         let start = fn() finish(Token(2 + 4 * 7)).;\nunit",
    );
    project.write(
        "b.eel",
        "import a.Token\n\
         let { opl 90 + = fn(a, b) a.add(b). }\n\
         let finish = fn(Token(x)) x;\nunit",
    );
    project.write("main.eel", "import a.start\nstart().");
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn importing_the_entry_file_preserves_constructor_identity() {
    let project = Project::new();
    project.write(
        "peer.eel",
        "import main.Token\nlet make = fn() Token(42);\nunit",
    );
    project.write(
        "main.eel",
        "import peer.make\nlet Token = fn(x) unit;\ncase make(). { Token(x) => x }",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn circular_initializers_fail_when_their_values_are_requested() {
    let project = Project::new();
    project.write("a.eel", "import b.value\nlet value = value;\nunit");
    project.write("b.eel", "import a\nlet value = a.value;\nunit");
    project.write("main.eel", "import a\n42");
    assert_exit(&project.run("main.eel"), 42, "", "");

    project.write("main.eel", "import a.value\nio.Io.print(value).");
    let output = project.run("main.eel");
    assert_failure(&output, "Circular module initialization");
    assert!(output.stdout.is_empty());
    let diagnostics = String::from_utf8_lossy(&output.stderr);
    assert!(diagnostics.contains("b.eel:2:"));
    assert!(diagnostics.contains("Imported here"));
}

#[test]
fn imports_in_a_cycle_are_still_checked_before_evaluation() {
    let project = Project::new();
    project.write("a.eel", "import b\nunit");
    project.write("b.eel", "import a.missing\nunit");
    project.write("main.eel", "import a\nio.Io.print(42).");
    let output = project.run("main.eel");
    assert_failure(&output, "a.eel` does not export `missing`");
    assert!(output.stdout.is_empty());

    // A failed link must not make a half-linked namespace usable in the REPL.
    let output = project.repl("import a\nimport a\n42\n");
    let diagnostics = String::from_utf8_lossy(&output.stderr);
    assert!(diagnostics.contains("a.eel` does not export `missing`"));
    assert!(diagnostics.contains("<repl:1>"));
    assert!(diagnostics.contains("<repl:2>"));
    assert_eq!(output.stdout, b"42\n");
}

#[test]
fn submodule_paths_cannot_be_defined_only_in_terms_of_each_other() {
    let project = Project::new();
    project.write("a.eel", "import b.child\nunit");
    project.write("b.eel", "import a.child\nunit");
    project.write("main.eel", "import a.child\nunit");
    assert_failure(
        &project.run("main.eel"),
        "Circular submodule path for `child`",
    );
}

#[test]
fn repl_keeps_imports_for_later_submissions_and_io_actions() {
    let project = Project::new();
    project.write(
        "first.eel",
        "let nil = fn() unit;\nlet value = fn(xs) case xs { nil() => 20 };\nunit",
    );
    project.write("second.eel", "let value = 22;\nunit");
    let output = project.repl(
        "import first\n\
         import std.io\n\
         let xs = first.nil()\n\
         import second.value;\n\
         let x <- io.Io.return(first.value(xs).).; io.Io.return(x + value).\n\
         first.value(xs). + it\n",
    );
    assert_success(&output, "42\n62\n", "");
}
