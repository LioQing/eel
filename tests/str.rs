mod common;

use common::{SourceFile, assert_exit, assert_failure, cli};

#[test]
fn str_counts_and_pops_unicode_scalars_without_mutating() {
    let source = SourceFile::new(
        "
        import std.str.{ Str, new }
        import std.opt.{ Option, Some, None }

        let empty = new()
        let single = empty.append('é').
        let text = single.append('🦀').
        let (last, rest) = text.pop().
        let (first, exhausted) = rest.pop().
        let (absent, still_empty) = exhausted.pop().

        case (last, first, absent, empty, text, rest, still_empty) {
            (Option(Some('🦀')), Option(Some('é')), Option(None()),
             Str() { len, append = fn(_), pop = fn() }, new(), Str(), Str()) =>
                case (len()., single.len()., text.len()., rest.len()., still_empty.len().) {
                    (0u, 1u, 2u, 1u, 0u) => 42
                }
        }
        ",
    );
    let output = cli().arg("--no-prelude").arg(&source.0).output().unwrap();
    assert_exit(&output, 42, "", "");
}

#[test]
fn prelude_binds_only_the_str_namespace_and_shares_the_bundled_constructor() {
    let source = SourceFile::new(
        "
        import std.str.Str

        let text = str.new().append('a').
        case (text, text.len().) { (Str(), 1u) => 42 }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
    for name in ["Str", "new"] {
        assert_failure(
            &SourceFile::new(name).run(),
            &format!("Variable `{name}` not found"),
        );
    }
}

#[test]
fn str_namespace_is_available_without_the_prelude_but_requires_std() {
    let implicit = SourceFile::new("str.Str().len().");
    let explicit = SourceFile::new("import std.str\nstr.Str().len().");
    let run = |source: &SourceFile, flag| cli().arg(flag).arg(&source.0).output().unwrap();
    for flag in ["--no-prelude", "--no-std"] {
        assert_failure(&run(&implicit, flag), "Variable `str` not found");
    }
    assert_exit(&run(&explicit, "--no-prelude"), 0, "", "");
    assert_failure(
        &run(&explicit, "--no-std"),
        "bundled standard library is disabled",
    );
}

#[test]
fn append_requires_a_char_at_application() {
    let source = SourceFile::new("import std.str.Str\nStr().append(42)");
    assert_failure(&source.run(), "Pattern c @ is(char) did not match value 42");
}

#[test]
fn str_backing_and_intrinsics_are_private() {
    for (program, diagnostic) in [
        (
            "import std.str.__str_append\nunit",
            "Module does not export `__str_append`",
        ),
        (
            "import std.str\nstr.__str_data",
            "Struct has no field `__str_data`",
        ),
        (
            "import std.str.Str\nlet text = Str().append('a').\ntext.__str_data",
            "Struct has no field `__str_data`",
        ),
        (
            "import std.str.Str\n__str_len",
            "Variable `__str_len` not found",
        ),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}
