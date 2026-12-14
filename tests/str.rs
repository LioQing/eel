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
                "🦀\"" => 1,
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
        io.Io.print(("🦀\"".push_back('\n')., str.Str.new()., Str())).
        "#,
    );
    assert_exit(&source.run(), 0, "(\"🦀\\\"\\n\", \"\", Str())\n", "");
}

#[test]
fn str_splits_unicode_scalars_without_mutating() {
    let source = SourceFile::new(
        r#"
        import std.str.Str
        import std.opt.{ Option, Some, None }

        let empty = Str.new().;
        let single = empty.push_back('🦀').;
        let text = single.push_front('é').;
        let Option(Some(tuple.Tuple() as pair)) = text.split_last().;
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
fn str_checks_emptiness_and_searches_for_chars_and_substrings() {
    let source = SourceFile::new(
        r#"
        let text = "é🦀z";
        let (true, false) = (str.Str.new()..is_empty()., text.is_empty().);
        let (true, true, false, false) =
            (text.contains('🦀')., text.contains("🦀z")., text.contains('a')., text.contains("éz").);
        let (true, true, false) =
            (text.starts_with('é')., text.starts_with("é🦀")., text.starts_with("🦀").);
        let (true, true, false) =
            (text.ends_with('z')., text.ends_with("🦀z")., text.ends_with('🦀').);
        let (true, true, true, false) =
            ("".contains("")., text.starts_with("")., text.ends_with("")., "".contains('é').);
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn str_concat_returns_a_new_string() {
    let source = SourceFile::new(
        r#"
        let left = "é";
        let right = str.Str.new()..push_back('🦀').;
        let joined = left.concat(right).;
        let ("é🦀", "é", "🦀", "é🦀", "é🦀") =
            (joined, left, right, "".concat(joined)., joined.concat("").);
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn str_search_and_concat_reject_wrong_argument_types_at_application() {
    for (method, argument) in [
        ("contains", "42"),
        ("starts_with", "42"),
        ("ends_with", "42"),
        ("concat", "'x'"),
    ] {
        let source = SourceFile::new(format!(r#""".{method}({argument})"#));
        assert_failure(&source.run(), &format!("did not match value {argument}"));
    }
}

#[test]
fn str_repeat_preserves_unicode_and_order() {
    let source = SourceFile::new(
        r#"
        let text = "é🦀";
        let "é🦀é🦀" = text.repeat(2).;
        let "é🦀" = text.repeat(1u).;
        let "é🦀" = text;
        let ("", "", "") = (text.repeat(0)., text.repeat(-2)., "".repeat(18446744073709551615u).);
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn str_repeat_rejects_non_integer_counts_and_oversized_results() {
    for (program, diagnostic) in [
        (r#""".repeat(true)"#, "did not match value true"),
        (
            r#""🦀".repeat(18446744073709551615u)."#,
            "Repeated string is too large",
        ),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}

#[test]
fn str_iter_yields_unicode_scalars_in_order_and_replays() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.{ Option, Some, None }

        let cursor = "é🦀a\r\n".iter().;
        let Option(Some(('é', tail))) = cursor.next().;
        let ['🦀', 'a', '\r', '\n'] = tail.collect(array.Array).;
        let ['é', '🦀', 'a', '\r', '\n'] = cursor.collect(array.Array).;
        let Option(None()) = str.Str.new()..iter()..next().;
        let ['z'] = Iter.from("z")..collect(array.Array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn str_from_iter_collects_characters_in_order() {
    let source = SourceFile::new(
        r#"
        import std
        import std.str.Str

        let "" = std.str.Str.new().;
        let "é🦀a\n" = "é🦀a\n".iter()..collect(str.Str).;
        let "🦀é" = Str.from_iter(['🦀', 'é'].iter().).;
        let "" = [].iter()..collect(str.Str).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn str_from_iter_stops_at_a_non_char() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.Option

        let tail = Iter(fn() { error("pulled past the invalid item"). });
        let cursor = Iter(fn() Option.some((unit, tail)).);
        cursor.collect(str.Str).
        "#,
    );
    assert_failure(&source.run(), "Expected a char from the iterator");
}

#[test]
fn str_try_from_iter_returns_results_without_pulling_past_invalid_input() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.Option
        import std.res.{ Result, Ok, Err }
        import std.str.Str

        let Result(Ok("🦀é")) = Str.try_from_iter(['🦀', 'é'].iter().).;
        let Result(Ok("")) = [].iter()..try_collect(str.Str).;

        let poison = Iter(fn() { error("pulled past the invalid item"). });
        let bad = Iter(fn() Option.some((unit, poison)).);
        let cursor = Iter(fn() Option.some(('a', bad)).);
        let Result(Err("Expected a char from the iterator")) = cursor.try_collect(str.Str).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn str_try_from_iter_does_not_catch_runtime_errors() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter

        let poison = Iter(fn() { error("iterator step failed"). });
        str.Str.try_from_iter(poison).
        "#,
    );
    assert_failure(&source.run(), "iterator step failed");
}

#[test]
fn prelude_binds_only_the_str_namespace_and_shares_the_bundled_constructor() {
    let source = SourceFile::new(
        "
        import std.str.Str

        let text = str.Str.new()..push_back('a').;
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
        assert_failure(&source.run(), "Pattern Char() as c did not match value 42");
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
            "import std.str.__str_iter_next\nunit",
            "Module does not export `__str_iter_next`",
        ),
        (
            "import std.str.__str_from_iter\nunit",
            "Module does not export `__str_from_iter`",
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
