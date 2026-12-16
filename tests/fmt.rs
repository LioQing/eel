mod common;

use common::{SourceFile, assert_exit, assert_failure};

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
            "Struct has no field `to_formatted_str`",
        ),
        ("opts.to_str().", "Struct has no field `to_str`"),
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
