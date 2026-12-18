mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn reverse_text_pulls_preserve_scalar_indices_and_utf8_boundaries() {
    let source = SourceFile::new(
        r#"
        import std.array.Array
        import std.opt.{ Option, None }

        let s = "é🍐a";
        let 3u = s.iter()..len().;
        let 7u = s.bytes()..len().;
        let [169u, 195u] = "é".bytes()..rev()..collect(Array).;
        let ((2u, 'a'), a) = s.char_indices()..next_back()..unwrap().;
        let ((0u, 'é'), b) = a.next()..unwrap().;
        let 1u = b.len().;
        let ((1u, '🍐'), c) = b.next_back()..unwrap().;
        let Option(None()) = c.next_back().;
        let ["", "a", "🍐", "é", ""] = s.split_with("")..rev()..collect(Array).;
        let ["🍐", "é"] = "  é　🍐  ".split()..rev()..collect(Array).;
        let lines = "\r\né\n\n🍐\r\nx\r".lines().;
        let ("x\r", d) = lines.next_back()..unwrap().;
        let ("", e) = d.next()..unwrap().;
        let ["🍐", "", "é"] = e.rev()..collect(Array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn reverse_search_keeps_the_forward_choice_of_overlapping_matches() {
    let source = SourceFile::new(
        r#"
        import std.array.Array
        import std.opt.{ Option, None }

        let ["a", "", ""] = "aaaaa".split_with("aa")..rev()..collect(Array).;
        let ["", "é", ""] = "::é::".split_with("::")..rev()..collect(Array).;
        let xs = "🍐ababaéaba".match_indices("aba").;
        let ((7u, "aba"), a) = xs.next_back()..unwrap().;
        let ((1u, "aba"), b) = a.next()..unwrap().;
        let Option(None()) = b.next_back().;
        let [(1u, "aba")] = "🍐ababa".match_indices("aba")..rev()..collect(Array).;
        let ["aa", "aa"] = "aaaaa".matches("aa")..rev()..collect(Array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn searches_and_slices_count_scalars_while_bytes_exposes_utf8() {
    let source = SourceFile::new(
        r#"
        import std.array.Array

        let s = "é🍐é🍐";
        let 3u = s.rfind('🍐')..unwrap().;
        let [(1u, "🍐"), (3u, "🍐")] = s.match_indices("🍐")..collect(Array).;
        let "🍐é" = s.slice(1, 3).;
        let true = s.try_split_at(5)..is_none().;
        let ("é", "é🍐") = s.split_once('🍐')..unwrap().;
        let ["é", "é🍐"] = s.splitn(2, "🍐")..collect(Array).;
        let [195u, 169u] = "é".bytes()..collect(Array).;
        let "STRASSE" = "Straße".to_uppercase().;
        let 'f' = Char.from_digit(15, 16)..unwrap().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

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
fn str_splits_unicode_scalars_without_mutating() {
    let source = SourceFile::new(
        r#"
        import std.str.Str
        import std.opt.{ Option, Some, None }
        import std.tuple

        let empty = Str();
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
        import std.str
        let text = "é🦀z";
        let (true, false) = (str.Str().is_empty()., text.is_empty().);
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
        import std.str
        let left = "é";
        let right = str.Str().push_back('🦀').;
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
fn split_and_join_preserve_empty_fields_and_unicode() {
    let source = SourceFile::new(
        r#"
        import std.array
        let words = " \té  🦀\n".split().;
        let "é/🦀" = "/".join(words).;
        let ["é", "🦀"] = words.collect(array.Array).;
        let [] = " \t".split()..collect(array.Array).;
        let ["", "a", "", ""] = "::a::::".split_with("::")..collect(array.Array).;
        let "a--b" = "-".join("a🦀🦀b".split_with('🦀').).;
        let ["", "é", "🦀", ""] = "é🦀".split_with("")..collect(array.Array).;
        let [""] = "".split_with(',')..collect(array.Array).;
        let "" = ",".join([].iter().).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
    assert_failure(
        &SourceFile::new(r#"",".join(["one", 2].iter().)."#).run(),
        "Expected a Str from the iterator",
    );
}

#[test]
fn str_lines_yields_unicode_text_without_line_endings() {
    let source = SourceFile::new(
        r#"
        import std.array
        let lines = "\r\n é \n\n🦀\r\n".lines().;
        let ["", " é ", "", "🦀"] = lines.collect(array.Array).;
        let ["a\rb", "c\r"] = "a\rb\nc\r".lines()..collect(array.Array).;
        let [""] = "\n".lines()..collect(array.Array).;
        let [] = "".lines()..collect(array.Array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn trimming_distinguishes_repeated_matches_from_single_affixes() {
    let source = SourceFile::new(
        r#"
        let padded = "　é \t";
        let ("é", "é \t", "　é") = (padded.trim()., padded.trim_start()., padded.trim_end().);
        let text = "abab🦀abab";
        let ("🦀", "🦀abab", "abab🦀") =
            (text.trim_with("ab")., text.trim_start_with("ab")., text.trim_end_with("ab").);
        let ("ab🦀abab", "abab🦀ab") = (text.trim_prefix("ab")., text.trim_suffix("ab").);
        let ("a", "a!!", "!!a", "a!", "!a") =
            ("!!a!!".trim_with('!')., "!!a!!".trim_start_with('!')., "!!a!!".trim_end_with('!').,
             "!a!".trim_prefix('!')., "!a!".trim_suffix('!').);
        let ("abc", "abc") = ("abc".trim_prefix("bc")., "abc".trim_with("").);
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn replacement_is_non_overlapping_and_requires_matching_types() {
    let source = SourceFile::new(
        r#"
        let text = "🦀a🦀";
        let ("éaé", "éa🦀", "🦀aé") =
            (text.replace('🦀', 'é')., text.replace_first('🦀', 'é')., text.replace_last('🦀', 'é').);
        let ("xx", "xa", "ax") =
            ("aaaa".replace("aa", "x")., "aaa".replace_first("aa", "x")., "aaa".replace_last("aa", "x").);
        let ("abc", "a!") = ("abc".replace_last("z", "x")., "a".replace_last("", "!").);
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
    assert_failure(
        &SourceFile::new(r#""x".replace('x', "y")."#).run(),
        "Expected two Chars or two Strs",
    );
}

#[test]
fn primitive_parsers_accept_display_text_and_report_invalid_input() {
    let source = SourceFile::new(
        r#"
        import std.res.{ Result, Ok, Err }
        import std.str
        let Signed = Int;
        let Int = unit;
        let _ { .. } = Signed;
        let _ { try_from_str = _, from_str } = Signed;
        let (-42, 42u, 1.25) =
            (from_str("-42")., "42".parse(Uint)., "1.25".parse(Float).);
        let (unit, true, '🦀') =
            ("unit".parse(Unit)., Bool.from_str("true")., "🦀".parse(Char).);
        let Result(Ok(-42)) = "-42".try_parse(Signed).;
        let Result(Ok(42u)) = Uint.try_from_str(42u.to_str().).;
        let Result(Err(str.Str())) = "9223372036854775808".try_parse(Signed).;
        let Result(Err(_)) = Uint.try_from_str("-1").;
        let Result(Err(_)) = Char.try_from_str("ab").;
        let Result(Err(_)) = Bool.try_from_str(" true").;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
    assert_failure(
        &SourceFile::new(r#""no".parse(Int)."#).run(),
        r#"Cannot parse "no" as int"#,
    );
}

#[test]
fn parse_delegates_to_custom_constructors_and_modules() {
    let source = SourceFile::new(
        r#"
        let {
            Name = fn(value) unit;
            Name = mod { let from_str = fn(text) Name(text.trim().); }
        }
        let target = mod { let try_from_str = fn(text) text.len().; };
        let Name("Ada") = " Ada ".parse(Name).;
        let 2u = "é🦀".try_parse(target).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn str_iter_yields_unicode_scalars_in_order_and_replays() {
    let source = SourceFile::new(
        r#"
        import std.opt.{ Option, Some, None }
        import std.array
        import std.str

        let cursor = "é🦀a\r\n".iter().;
        let Option(Some(('é', tail))) = cursor.next().;
        let ['🦀', 'a', '\r', '\n'] = tail.collect(array.Array).;
        let ['é', '🦀', 'a', '\r', '\n'] = cursor.collect(array.Array).;
        let Option(None()) = str.Str().iter()..next().;
        let ['z'] = "z".iter()..collect(array.Array).;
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
        import std.str.{ ., Str }

        let "" = std.str.Str();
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
        import std.str

        let tail = Iter.forward(fn() { error("pulled past the invalid item"). }).;
        let cursor = Iter.forward(fn() Option.some((unit, tail)).).;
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
        let Result(Ok("")) = [].iter()..try_collect(Str).;

        let poison = Iter.forward(fn() { error("pulled past the invalid item"). }).;
        let bad = Iter.forward(fn() Option.some((unit, poison)).).;
        let cursor = Iter.forward(fn() Option.some(('a', bad)).).;
        let Result(Err("Expected a char from the iterator")) = cursor.try_collect(Str).;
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
        import std.str.Str

        let poison = Iter.forward(fn() { error("iterator step failed"). }).;
        Str.try_from_iter(poison).
        "#,
    );
    assert_failure(&source.run(), "iterator step failed");
}

#[test]
fn qualified_and_direct_imports_share_the_str_constructor() {
    let source = SourceFile::new(
        "
        import std.str.{ ., Str }

        let text = str.Str().push_back('a').;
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
            "Module `std/str.eel` does not export `__str_push`",
        ),
        (
            "import std.str.__str_iter_next\nunit",
            "Module `std/str.eel` does not export `__str_iter_next`",
        ),
        (
            "import std.str.__str_from_iter\nunit",
            "Module `std/str.eel` does not export `__str_from_iter`",
        ),
        (
            "import std.str\nstr.__str_data",
            "Module `std/str.eel` has no field `__str_data`",
        ),
        (
            "import std.str.Str\nlet text = Str().push_back('a').;\ntext.__str_data",
            "Struct `Str` has no field `__str_data`",
        ),
        (
            "import std.str.Str\n__str_len",
            "Variable `__str_len` not found",
        ),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}
