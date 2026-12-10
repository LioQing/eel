mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn literals_construct_str_and_match_exact_contents() {
    let source = SourceFile::new(
        r#"
        import std.str.Str
        let str = unit;
        let text = "🦀\"".push_back('\n').;
        case (text, "", text.len().) {
            (Str(), "", 3u) => case text {
                "🦀\"" => 1;
                "🦀\"\n" => 42
            }
        }
    "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn prints_string_contents_with_quotes_and_escapes() {
    let source = SourceFile::new(
        r#"
        let Str = fn() unit;
        io.print(("🦀\"".push_back('\n')., str.new()., Str())).
        "#,
    );
    assert_exit(&source.run(), 0, "(\"🦀\\\"\\n\", \"\", Str())\n", "");
}

#[test]
fn str_splits_unicode_scalars_without_mutating() {
    let source = SourceFile::new(
        r#"
        import std.str.{ Str, new }
        import std.opt.{ Option, Some, None }

        let empty = new().;
        let single = empty.push_back('🦀').;
        let text = single.push_front('é').;
        let Option(Some(pair @ tuple.Tuple())) = text.split_last().;
        let ("é", '🦀') = pair;

        case (text.split_first()., single.split_last()., single.split_first().,
              empty.split_last()., empty.split_first()., text, text.len()., single) {
            (Option(Some(('é', "🦀"))), Option(Some(("", '🦀'))), Option(Some(('🦀', ""))),
             Option(None()), Option(None()), "é🦀", 2u, "🦀") => 42
        }
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn str_reads_and_slices_by_unicode_scalar_with_clamped_counts() {
    let source = SourceFile::new(
        r#"
        import std.opt.{ Option, Some, None }

        let text = "é🦀z";
        let (Option(Some('é')), Option(Some('z')), Option(Some('🦀'))) =
            (text.first()., text.last()., text.get(1u).);
        let (Option(None()), Option(None()), Option(None()), Option(None())) =
            ("".first()., "".last()., text.get(-1)., text.get(3).);
        let ("é🦀", "🦀z", "", "é🦀z", "é🦀z", "", "") =
            (text.take(2)., text.drop(1u)., text.take(-1)., text.drop(-1).,
             text.take(18446744073709551615u)., text.drop(18446744073709551615u)., "".take(1).);
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn prelude_binds_only_the_str_namespace_and_shares_the_bundled_constructor() {
    let source = SourceFile::new(
        "
        import std.str.Str

        let text = str.new()..push_back('a').;
        case (text, text, text.len().) { (Str(), _(..), 1u) => 42 }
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
fn push_requires_a_char_at_application() {
    for method in ["push_back", "push_front"] {
        let source = SourceFile::new(format!("import std.str.Str\nStr().{method}(42)"));
        assert_failure(&source.run(), "Pattern c @ Char() did not match value 42");
    }
}

#[test]
fn str_backing_and_intrinsics_are_private() {
    for (program, diagnostic) in [
        (
            "import std.str.__str_push\nunit",
            "Module does not export `__str_push`",
        ),
        (
            "import std.str\nstr.__str_data",
            "Struct has no field `__str_data`",
        ),
        (
            "import std.str.Str\nlet text = Str().push_back('a').;\ntext.__str_data",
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
