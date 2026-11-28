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
    project.write("main.eel", "io.Io(io.print(42).)");
    assert_success(&project.run("main.eel"), "42\n", "");
    assert_success(&project.repl("io.Io(io.print(42).)\n"), "42\nunit\n", "");

    for name in ["print", "Io", "IoMonad", "Print"] {
        project.write("main.eel", name);
        assert_failure(
            &project.run("main.eel"),
            &format!("Variable `{name}` not found"),
        );
    }
}

#[test]
fn explicit_std_imports_and_the_prelude_share_constructor_identity() {
    let project = Project::new();
    project.write(
        "producer.eel",
        "let plan = import \"std/io\".print(42).\nunit",
    );
    let source = "let Print = io.Print\ncase import \"producer.eel\".plan { Print(x) => x }";
    project.write("main.eel", source);
    assert_exit(&project.run("main.eel"), 42, "", "");

    assert_success(
        &project
            .repl("let Print = io.Print\ncase import \"std/io\".print(42). { Print(x) => x }\n"),
        "42\n",
        "",
    );
}

#[test]
fn a_file_copy_of_std_io_does_not_supply_io_constructors() {
    let project = Project::new();
    project.write("std/io", include_str!("../src/std/io.eel"));
    project.write("main.eel", "io.Io(import \"./std/io\".Print(42))");
    assert_failure(
        &project.run("main.eel"),
        "Expected an IO action (`IoReturn`",
    );
}

#[test]
fn no_prelude_requires_an_explicit_std_import_in_files_and_the_repl() {
    let project = Project::new();
    project.write("main.eel", "io.Io(io.print(42).)");
    assert_failure(
        &project.run_with_args("main.eel", &["--no-prelude"]),
        "Variable `io` not found",
    );

    project.write(
        "main.eel",
        "let io = import \"std/io\"\nio.Io(io.print(42).)",
    );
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
        "io\nlet io = import \"std/io\"\nio.Io(io.print(42).)\n",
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
    project.write("std/io", "let answer = 40\nunit");
    project.write("main.eel", "import \"./std/io\".answer + 2");
    assert_exit(
        &project.run_with_args("main.eel", &["--no-std"]),
        42,
        "",
        "",
    );

    project.write("main.eel", "io.Io(io.print(99).)");
    assert_failure(
        &project.run_with_args("main.eel", &["--no-std"]),
        "Variable `io` not found",
    );

    project.write("main.eel", "import \"std/io\".answer");
    assert_failure(
        &project.run_with_args("main.eel", &["--no-std"]),
        "bundled standard library is disabled (--no-std)",
    );

    let output = project.repl_with_args(
        "io\nimport \"std/io\"\nimport \"./std/io\".answer + 2\n",
        &["--no-std"],
    );
    assert!(output.status.success(), "{output:?}");
    assert_eq!(output.stdout, b"42\n");
    let stderr = String::from_utf8(output.stderr).unwrap();
    assert!(stderr.contains("Variable `io` not found"), "{stderr}");
    assert!(
        stderr.contains("bundled standard library is disabled"),
        "{stderr}"
    );
}

#[test]
fn unknown_bundled_module_does_not_fall_back_to_the_filesystem() {
    let project = Project::new();
    project.write("std/unknown", "42");
    project.write("main.eel", "import \"std/unknown\".");
    assert_failure(
        &project.run("main.eel"),
        "Unknown bundled module `std/unknown`",
    );
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn imports_are_lazy_structs_with_fields_and_a_result() {
    let project = Project::new();
    project.write(
        "list 🦀.eel",
        "let nil = fn() unit\n\
         let length = fn(xs) case xs { nil() => 0 }\n\
         length(nil()). + 42",
    );
    project.write(
        "main.eel",
        "let list = import \"./list 🦀.eel\"\n\
         let never_called = fn() { import \"missing.eel\" }\n\
         list.length(list.nil()). + list.",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");

    project.write("list 🦀.eel", "let value = 42\n1 / 0");
    project.write("main.eel", "import \"list 🦀.eel\".value");
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn nested_imports_share_constructors_across_path_aliases() {
    let project = Project::new();
    project.write(
        "list.eel",
        "let nil = fn() unit\nlet length = fn(xs) case xs { nil() => 42 }\nunit",
    );
    project.write(
        "nested/producer.eel",
        "let make = fn() { import \"../list.eel\".nil() }\nunit",
    );
    project.write(
        "main.eel",
        "let producer = import \"./nested/producer.eel\"\n\
         let list = import \"./list.eel\"\n\
         list.length(producer.make().).",
    );
    assert_exit(&project.run("main.eel"), 42, "", "");
}

#[test]
fn modules_do_not_capture_callers_or_run_io_on_import() {
    let project = Project::new();
    project.write("isolated.eel", "let value = secret\nunit");
    project.write("main.eel", "let secret = 42\nimport \"isolated.eel\".value");
    let output = project.run("main.eel");
    assert_failure(&output, "Variable `secret` not found");
    assert!(String::from_utf8_lossy(&output.stderr).contains("isolated.eel:1:13"));

    project.write(
        "action.eel",
        "let io = import \"std/io\"\nlet value = 42\nio.Io(io.print(value).)",
    );
    project.write("main.eel", "import \"action.eel\".value");
    assert_exit(&project.run("main.eel"), 42, "", "");
    project.write("main.eel", "import \"action.eel\".");
    assert_success(&project.run("main.eel"), "42\n", "");
}

#[test]
fn import_errors_point_to_the_correct_file() {
    let project = Project::new();
    project.write("main.eel", "import \"bad.eel\".");
    let missing = project.run("main.eel");
    assert_failure(&missing, "Failed to read import");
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
fn import_requires_a_quoted_path() {
    for source in ["import path", "\"not-an-expression.eel\""] {
        assert_failure(&SourceFile::new(source).run(), "Parsing failed");
    }
    assert_failure(
        &SourceFile::new("import \"unterminated.eel").run(),
        "Lexing failed",
    );
}

#[test]
fn modules_can_refer_back_as_values_but_cannot_force_a_cycle() {
    let project = Project::new();
    project.write("a.eel", "let b = import \"b.eel\"\nlet value = 42\nunit");
    project.write("b.eel", "let a = import \"a.eel\"\nunit");
    project.write("main.eel", "import \"a.eel\".b.a.value");
    assert_exit(&project.run("main.eel"), 42, "", "");

    project.write("a.eel", "let value = import \"b.eel\".value\nunit");
    project.write("b.eel", "let value = import \"./a.eel\".value\nunit");
    project.write("main.eel", "import \"a.eel\".value");
    assert_failure(&project.run("main.eel"), "Circular module evaluation");
}

#[test]
fn repl_keeps_imports_and_can_load_more_inside_an_io_action() {
    let project = Project::new();
    project.write(
        "first.eel",
        "let nil = fn() unit\nlet value = fn(xs) case xs { nil() => 20 }\nunit",
    );
    project.write("second.eel", "let value = 22\nunit");
    let output = project.repl(
        "let first = import \"./first.eel\"\n\
         let xs = import \"first.eel\".nil()\n\
         io.Io(io.io_bind(io.io_return(first.value(xs).)., fn(x) { io.io_return(x + import \"second.eel\".value). }).)\n\
         first.value(xs). + it\n",
    );
    assert_success(&output, "42\n62\n", "");
}
