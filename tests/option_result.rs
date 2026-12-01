mod common;

use common::{SourceFile, assert_exit, assert_failure, cli};

#[test]
fn option_preserves_absence_and_recovers_lazily() {
    let source = SourceFile::new(
        "
        import std.opt.{ some, none }

        let missing = none().
        let skipped = {
            let (x, y) <- missing
            error().
        }
        let recovered = skipped.or_else(fn() some(42).).
        let filtered = recovered.filter(fn(n) n.eq(42).).
        let discarded = filtered.filter(fn(_) false).

        if skipped.is_none(). {
            if discarded.is_some(). { error(). } else {
                filtered.unwrap_or_else(fn() error().).
            }
        } else { error(). }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn result_preserves_and_transforms_errors() {
    let source = SourceFile::new(
        "
        import std.res.{ ok, err }

        let failed = err(40).
        let skipped = failed.map(fn(_) error().).
        let mapped = skipped.map_err(fn(n) n.add(2).).
        let recovered = mapped.or_else(fn(n) ok(n).).
        let preserved = recovered.map_err(fn(_) error().).

        if mapped.is_err(). {
            if (mapped.unwrap_err().).eq(42). {
                preserved.unwrap_or_else(fn(_) error().).
            } else { error(). }
        } else { error(). }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn constructors_and_continuations_reject_wrong_wrappers() {
    for expression in [
        "let Some = fn(value) unit\nOption(Some(42))",
        "Result(None())",
        "Option(Some(42)).and_then(fn(n) Result(Ok(n))).",
        "Result(Err(42)).or_else(fn(n) Option(Some(n))).",
    ] {
        let source = SourceFile::new(format!(
            "import std.opt.{{ Option, Some, None }}\n\
             import std.res.{{ Result, Ok, Err }}\n{expression}"
        ));
        assert_failure(&source.run(), "did not match value");
    }
}

#[test]
fn unwrapping_the_wrong_variant_raises_an_error() {
    for expression in [
        "Option(None()).unwrap().",
        "Result(Err('Z')).unwrap().",
        "Result(Ok(42)).unwrap_err().",
    ] {
        let source = SourceFile::new(format!(
            "import std.opt.{{ Option, None }}\n\
             import std.res.{{ Result, Ok, Err }}\n{expression}"
        ));
        assert_failure(&source.run(), "Explicit error");
    }
}

#[test]
fn option_and_result_can_be_imported_without_the_prelude() {
    let source = SourceFile::new(
        "
        import std
        import std.opt.{ Option, Some }
        import std.res.Ok

        let maybe = std.opt.Option(Some(40))
        let result = std.res.Result(Ok(2))
        case maybe {
            Option(Some(n)) => n.add(result.unwrap().).
        }
        ",
    );
    let run = |flag: &str| cli().arg(flag).arg(&source.0).output().unwrap();
    assert_exit(&run("--no-prelude"), 42, "", "");
    assert_failure(&run("--no-std"), "bundled standard library is disabled");
}
