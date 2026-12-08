mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn literals_construct_str_and_match_exact_contents() {
    let source = SourceFile::new(
        r#"
        import std.str.Str
        let str = unit;
        let text = "🦀\"".append('\n').;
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
        io.print(("🦀\"".append('\n')., str.new()., Str())).
        "#,
    );
    assert_exit(&source.run(), 0, "(\"🦀\\\"\\n\", \"\", Str())\n", "");
}

#[test]
fn str_counts_and_pops_unicode_scalars_without_mutating() {
    let source = SourceFile::new(
        "
        import std.str.{ Str, new }
        import std.opt.{ Option, Some, None }

        let empty = new().;
        let single = empty.append('é').;
        let text = single.append('🦀').;
        let pair @ tuple.Tuple() = text.pop().;
        let (last, rest) = pair;
        let (first, exhausted) = rest.pop().;
        let (absent, still_empty) = exhausted.pop().;

        case (last, first, absent, empty, text, rest, still_empty) {
            (Option(Some('🦀')), Option(Some('é')), Option(None()),
             Str() { len, append = fn(_), pop = fn() }, Str(), Str(), Str()) =>
                case (len()., single.len()., text.len()., rest.len()., still_empty.len().,
                      pair.get(0)..unwrap().) {
                    (0u, 1u, 2u, 1u, 0u, Option(Some('🦀'))) => 42
                }
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn prelude_binds_only_the_str_namespace_and_shares_the_bundled_constructor() {
    let source = SourceFile::new(
        "
        import std.str.Str

        let text = str.new()..append('a').;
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
fn append_requires_a_char_at_application() {
    let source = SourceFile::new("import std.str.Str\nStr().append(42)");
    assert_failure(&source.run(), "Pattern c @ Char() did not match value 42");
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
            "import std.str.Str\nlet text = Str().append('a').;\ntext.__str_data",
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
