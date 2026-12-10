mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn option_preserves_absence_and_recovers_lazily() {
    let source = SourceFile::new(
        "
        import std.opt.{ some, none }

        let missing = none().;
        let skipped = {
            let (x, y) <- missing;
            error().
        };
        let recovered = skipped.or_else(fn() some(42).).;
        let filtered = recovered.filter(fn(n) n.eq(42).).;
        let discarded = filtered.filter(fn(_) false).;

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

        let failed = err(40).;
        let skipped = failed.map(fn(_) error().).;
        let mapped = skipped.map_err(fn(n) n.add(2).).;
        let recovered = mapped.or_else(fn(n) ok(n).).;
        let preserved = recovered.map_err(fn(_) error().).;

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
        assert_failure(&source.run(), "Pattern f @ fn(_) did not match value");
    }
}

#[test]
fn map_can_change_payload_types_and_skips_absence_and_errors() {
    let source = SourceFile::new(
        "
        import std.opt.{ Option, Some, None, some, none }
        import std.res.{ Result, Ok, Err, ok, err }

        let present = some(20)..map(fn(n) (n, true)).;
        let missing = none()..map(fn(_) error().).;
        let success = ok('x')..map(fn(_) 22).;
        let failure = err(true)..map(fn(_) error().).;
        case (present, missing, success, failure) {
            (Option(Some((a @ Int(), true))), Option(None()),
             Result(Ok(b @ Int())), Result(Err(true))) => a + b
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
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
