mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn conversions_preserve_nested_absence_and_do_not_force_fallbacks() {
    let source = SourceFile::new(
        r#"
        import std.opt.{ Option, Some, None }
        import std.res.{ Result, Ok, Err }

        let fail = fn() error("unexpected fallback").;
        let Option(None()) = false.then(fail).;
        let Result(Ok(42)) = true.then_some(42)..ok_or_else(fail).;
        let Result(Err(7)) = Option.none()..ok_or(7).;
        let Option(Some(7)) = Result.err(7)..err().;
        let Option(None()) = Result.err(7)..ok().;
        let Result(Ok(Option(None()))) = Option.none()..transpose().;
        let Option(Some(Result(Err(7)))) = Result.err(7)..transpose().;
        let Option(None()) = Result.ok(Option.none().)..transpose().;
        let (a, b) = Option.some((40, 2))..unzip().;
        a.zip_with(b, fn(x, y) { x + y })..iter()..sum().
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn option_preserves_absence_and_recovers_lazily() {
    let source = SourceFile::new(
        "
        import std.opt.Option

        let missing = Option.none().;
        let skipped = {
            let (x, y) <- missing;
            error(\"absent binding ran its continuation\").
        };
        let recovered = skipped.or_else(fn() Option.some(42).).;
        let filtered = recovered.filter(fn(n) n.eq(42).).;
        let discarded = filtered.filter(fn(_) false).;

        if skipped.is_none(). {
            if discarded.is_some(). { error(\"filter kept the value\"). } else {
                filtered.unwrap_or_else(fn() error(\"present option ran the fallback\").).
            }
        } else { error(\"unexpected variant\"). }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn result_preserves_and_transforms_errors() {
    let source = SourceFile::new(
        "
        import std.res.Result

        let failed = Result.err(40).;
        let skipped = failed.map(fn(_) error(\"map ran on Err\").).;
        let mapped = skipped.map_err(fn(n) n.add(2).).;
        let recovered = mapped.or_else(fn(n) Result.ok(n).).;
        let preserved = recovered.map_err(fn(_) error(\"map_err ran on Ok\").).;

        if mapped.is_err(). {
            if (mapped.unwrap_err().).eq(42). {
                preserved.unwrap_or_else(fn(_) error(\"Ok ran the fallback\").).
            } else { error(\"expected the mapped reason\"). }
        } else { error(\"expected Err\"). }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn constructors_and_continuations_reject_wrong_wrappers() {
    for expression in [
        "let Some = fn(value) unit;\nOption(Some(42))",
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
fn map_rejects_wrong_callback_arity_at_application() {
    for expression in [
        "Option(None()).map(fn() 42)",
        "Result(Err(unit)).map(fn(x, y) (x, y))",
    ] {
        let source = SourceFile::new(format!(
            "import std.opt.{{ Option, None }}\n\
             import std.res.{{ Result, Err }}\n{expression}"
        ));
        assert_failure(&source.run(), "Pattern fn(_) as f did not match value");
    }
}

#[test]
fn map_can_change_payload_types_and_skips_absence_and_errors() {
    let source = SourceFile::new(
        "
        import std.opt.{ Option, Some, None }
        import std.res.{ Result, Ok, Err }

        let present = Option.some(20)..map(fn(n) (n, true)).;
        let missing = Option.none()..map(fn(_) error(\"map ran on None\").).;
        let success = Result.ok('x')..map(fn(_) 22).;
        let failure = Result.err(true)..map(fn(_) error(\"map ran on Err\").).;
        case (present, missing, success, failure) {
            (Option(Some((Int() as a, true))), Option(None()),
             Result(Ok(Int() as b)), Result(Err(true))) => a + b
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn unwrapping_the_wrong_variant_raises_an_error() {
    for (expression, message) in [
        ("Option(None()).unwrap().", "Option.unwrap() called on None"),
        (
            r#"let failure = Result(Err("private reason")); failure.unwrap()."#,
            "Result.unwrap() called on Err",
        ),
        (
            "Result(Ok(42)).unwrap_err().",
            "Result.unwrap_err() called on Ok",
        ),
    ] {
        let source = SourceFile::new(format!(
            "import std.opt.{{ Option, None }}\n\
             import std.res.{{ Result, Ok, Err }}\n{expression}"
        ));
        let output = source.run();
        assert_failure(&output, message);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(!stderr.contains("private reason"), "{stderr}");
    }
}

#[test]
fn option_and_result_can_be_imported_through_the_std_namespace() {
    let source = SourceFile::new(
        "
        import std
        import std.opt.{ Option, Some }
        import std.res.Ok

        let maybe = std.opt.Option(Some(40));
        let result = std.res.Result(Ok(2));
        case maybe {
            Option(Some(n)) => n.add(result.unwrap().).
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}
