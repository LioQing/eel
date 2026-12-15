mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn format_calls_to_str_for_each_gap() {
    let source = SourceFile::new(
        r#"
        import std
        import std.fmt.format
        let Label = fn(name) { let to_str = fn() name; };
        let values = [Label("count"), 42u, "🦀", true].iter().;
        let "count: 42 🦀 (true)" = format(["", ": ", " ", " (", ")"].iter()., values).;
        let "plain" = std.fmt.format(["plain"].iter()., [].iter().).;
        let "" = format([].iter()., [].iter().).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn format_rejects_missing_or_extra_values() {
    for values in ["[]", "[1, 2]"] {
        let source = SourceFile::new(format!(
            "import std.fmt.format\nformat([\"a\", \"b\"].iter()., {values}.iter().)."
        ));
        assert_failure(&source.run(), "format expects one value");
    }
}
