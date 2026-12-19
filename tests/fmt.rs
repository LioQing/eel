mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn interpolation_formats_expressions_and_nested_strings() {
    let source = SourceFile::new(
        r#"
        import std
        let name = "Eel";
        let "Hello Eel {x} 0x7b******" = $"Hello {name} {{x}} {123, *<#10x }";
        let add = fn(a, b) { a + b };
        let "5:🦀éa🦀🦀" = std.fmt.$"{add(1, 2). + 2}:{"éab", 🦀^5.2}";
        let "{a3}" = $"{{{$"a{ { let n = 3; n } }"}}}";
        let "" = $"";
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn custom_prefix_receives_literal_parts_and_unparsed_specifiers() {
    let source = SourceFile::new(
        r#"
        let custom = mod {
            let check = fn(parts, values) {
                let ("{", rest) = parts.next()..unwrap().;
                let ("", rest) = rest.next()..unwrap().;
                let ("", _) = rest.next()..unwrap().;
                let (((1, 2), "custom, spec"), rest) = values.next()..unwrap().;
                let ((42, ""), _) = rest.next()..unwrap().;
                42
            };
        };
        custom.check"{{{(1, 2), custom, spec  }{42}"
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn format_options_parse_in_rust_order_and_reject_invalid_counts() {
    let source = SourceFile::new(
        r##"
        import std.fmt.FormatOptions
        let "+0x00002A" = FormatOptions.from_str("+#09X")..format(42u).;
        let "1.23e2" = FormatOptions.try_from_str(".2e")..unwrap()..format(123).;
        let "00042" = FormatOptions.from_str("00005")..format(42).;
        let "ab" = FormatOptions.from_str(".0002")..format("abc").;
        let ">>>a" = FormatOptions.from_str(">>4")..format("a").;
        let true = FormatOptions.try_from_str("65535.65535")..is_ok().;
        let true = FormatOptions.try_from_str("65536")..is_err().;
        let true = FormatOptions.try_from_str(".65536")..is_err().;
        let true = FormatOptions.try_from_str(".")..is_err().;
        let true = FormatOptions.try_from_str("*<10#x")..is_err().;
        let true = FormatOptions.try_from_str("??")..is_err().;
        let true = FormatOptions.try_from_str("?x")..is_err().;
        42
        "##,
    );
    assert_exit(&source.run(), 42, "", "");
    assert_failure(&SourceFile::new(r#"$"{1, bad}""#).run(), "as FormatOptions");
}

#[test]
fn trailing_question_mark_selects_debug_formatting() {
    let source = SourceFile::new(
        r#"
        import std.fmt.FormatOptions
        let "\"a\\n\\\"🦀\" '\\t' 2.0 true unit" = $"{"a\n\"🦀", ?} {'\t', ?} {2.0, ?} {true, ?} {unit, ?}";
        let "0x002A 101 1.2e2" = $"{42u, #06X?} {5, b?} {120.0, .1e?}";
        let "??a" = $"{"a", ?>3}";
        let opts = FormatOptions.new()..debug(true)..width(8)..precision(1).;
        let "\"abc\"" = opts.format("abc").;
        let "     2.0" = opts.format(2.0).;
        let "a       " = opts.debug(false)..format("abc").;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn structural_debug_skips_initializers_and_display_methods() {
    let source = SourceFile::new(
        r#"
        import std
        import std.fmt.FormatOptions
        import std.tuple.Tuple
        let Label = fn(name) {
            let unused = error("unexpected initialization").;
            let to_formatted_str = fn(_) error("unexpected formatter").;
        };
        let debug = FormatOptions.new()..debug(true).;
        let "[Label(name=\"eel\"), (2.0, '\\n'), []]" =
            debug.format([Label("eel"), (2.0, '\n'), []]).;
        let "[\n    (\n        1,\n        2,\n    ),\n]" = $"{[(1, 2)], #?}";
        let "[0f, ff]" = $"{[15, 255u], 02x?}";
        let "Tuple() (2.0,)" = $"{Tuple(), ?} {(2.0,), ?}";
        let hole = #(x) x;
        let "<fn Label> <mod> <template>" = $"{Label, ?} {std, ?} {hole, ?}";
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn debug_dispatches_custom_methods_recursively_with_original_options() {
    let source = SourceFile::new(
        r##"
        import std.io.Io
        let Tag = fn(value) {
            let to_formatted_str = fn(_) "display";
            let to_formatted_dbg_str = fn(opts) { "<" + opts.format(value). + ">" };
        };
        let "display <\"eel\">" = $"{Tag("eel")} {Tag("eel"), ?}";
        let "[(<002A>,)]" = $"{[(Tag(42),)], 04X?}";
        let "[\n    <[\n        1,\n    ]>,\n]" = $"{[Tag([1])], #?}";
        Io.dbg(Tag("eel")).
        "##,
    );
    assert_exit(&source.run(), 0, "<\"eel\">\n", "");
}

#[test]
fn debug_does_not_mask_custom_formatter_errors() {
    for (method, message) in [
        ("fn(_) 42", "`to_formatted_dbg_str` must return a Str"),
        ("fn(_) error(\"formatter failed\").", "formatter failed"),
        ("error(\"initializer failed\").", "initializer failed"),
    ] {
        let source = SourceFile::new(format!(
            "let Bad = fn() {{ let to_formatted_dbg_str = {method}; }}; $\"{{[Bad()], ?}}\""
        ));
        assert_failure(&source.run(), message);
    }
}

#[test]
fn debug_shows_native_collection_contents() {
    let source = SourceFile::new(
        r#"
        import std.collections.{ Map, TreeMap, Set, TreeSet, Heap, Deque }
        let map = Map().insert("key", [1, 2]).;
        let "{\"key\": [1, 2]}" = $"{map, ?}";
        let "{1: true}" = $"{TreeMap().insert(1, true)., ?}";
        let "{1} {2}" = $"{Set().insert(1)., ?} {TreeSet().insert(2)., ?}";
        let "[3, 1] [1, 3]" = $"{[1, 3].iter()..collect(Heap)., ?} {[1, 3].iter()..collect(Deque)., ?}";
        let "{} {} [] []" = $"{Map(), ?} {Set(), ?} {Heap(), ?} {Deque(), ?}";
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn format_passes_each_values_options_to_its_formatter() {
    let source = SourceFile::new(
        r#"
        import std
        import std.fmt.{ FormatOptions, format, format_methods }
        let Label = fn(name) {
            let to_formatted_str = fn(opts) opts.format(name).;
            let _ { to_str } = format_methods(to_formatted_str).;
        };
        let "count" = Label("count").to_str().;
        let opts = FormatOptions.new().;
        let values = [(Label("count"), opts.width(6).), (42u, opts.style('X').),
                      ("🦀", opts), (true, opts)].iter().;
        let "count : 2A 🦀 (true)" = format(["", ": ", " ", " (", ")"].iter()., values).;
        let "plain" = std.fmt.format(["plain"].iter()., [].iter().).;
        let "" = format([].iter()., [].iter().).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn format_rejects_missing_or_extra_values() {
    for values in ["[]", "[(1, opts), (2, opts)]"] {
        let source = SourceFile::new(format!(
            "import std.fmt.{{ FormatOptions, format }}\nlet opts = FormatOptions.new().;\nformat([\"a\", \"b\"].iter()., {values}.iter().)."
        ));
        assert_failure(&source.run(), "format expects one value");
    }
}

#[test]
fn format_rejects_invalid_options_and_unpaired_values() {
    for (expr, message) in [
        ("opts.width(-1).", "Format width and precision"),
        ("opts.precision(65536u).", "Format width and precision"),
        ("opts.style('b')..format(1.5).", "Unsupported format style"),
        (
            "opts.style('x')..format(\"42\").",
            "Unsupported format style",
        ),
        (
            "opts.format([1]).",
            "Struct `Array` has no field `to_formatted_str`",
        ),
        (
            "opts.to_str().",
            "Struct `FormatOptions` has no field `to_str`",
        ),
        (
            "format([\"\", \"\"].iter()., [1].iter().).",
            "FormatOptions",
        ),
    ] {
        let source = SourceFile::new(format!(
            "import std.fmt.{{ FormatOptions, format }}\nlet opts = FormatOptions.new().;\n{expr}"
        ));
        assert_failure(&source.run(), message);
    }
}

#[test]
fn format_options_match_rust_numeric_and_text_formatting() {
    let source = SourceFile::new(
        r#"
        import std.fmt.FormatOptions
        let opts = FormatOptions.new().;
        let base = opts.alternate(true)..width(9)..zero_pad(true)..sign('+').;
        let "+0x00002A" = base.style('X')..format(42u).;
        let "+0b000101" = base.style('b')..format(5).;
        let "+0o000052" = base.style('o')..format(42).;
        let "ffffffffffffffff" = opts.style('x')..format(-1).;
        let "-00000042" = base.align('<')..format(-42).;
        let "1.23e2" = opts.precision(2)..style('e')..format(123.0).;
        let "1.230E2" = opts.style('E')..precision(3u)..format(123).;
        let "2.50" = opts.precision(2)..format(2.5).;
        let "🦀éa🦀🦀" = opts.fill('🦀')..align('^')..precision(2)..width(5)..format("éab").;
        let "  42" = opts.width(4)..format(42).;
        let "a   " = opts.width(4)..format('a').;
        let "  un" = opts.align('>')..width(4)..precision(2)..format(unit).;
        let "éab" = "éab".to_str().;
        let "unit" = unit.to_str().;
        let "42" = 42u.to_str().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}
