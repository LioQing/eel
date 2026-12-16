mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn literals_use_the_bundled_tuple_constructor_even_when_shadowed() {
    let source = SourceFile::new(
        "
        import std.tuple.Tuple
        let TupleCtor = Tuple;
        let tuple = unit;
        let Tuple = fn() unit;
        case (20, (22,)) {
            Tuple() => 1,
            TupleCtor() as t => case t { (a, (b,)) => { a + b } }
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");

    let source = SourceFile::new(
        "
        import std.tuple.{ ., Tuple }
        let Tuple() as t = (42,);
        case () {
            Tuple() => 1,
            unit => case (t, tuple.Tuple()) { (tuple.Tuple(), (..)) => 42 }
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn get_returns_an_option_without_forcing_elements() {
    let source = SourceFile::new(
        "
        import std.opt.{ Option, Some, None }
        import std.tuple
        let Delayed = fn(value) error(\"tuple element was forced\").;
        let t = (Delayed(20), unit, 22);
        let tuple.Tuple() as empty = tuple.Tuple();
        case (t.get(0)., t.get(1u)., t.get(2)., t.get(3).,
              t.get(-1)., t.get(18446744073709551615u)., empty.get(0).) {
            (Option(Some(Delayed(a))), Option(Some(unit)), Option(Some(b)),
             Option(None()), Option(None()), Option(None()), Option(None())) => { a + b }
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn get_requires_an_integer_at_application_and_keeps_backing_private() {
    for (program, diagnostic) in [
        ("(42,).get('a')", "did not match value 'a'"),
        (
            "(42,).__tuple_data",
            "Struct `Tuple` has no field `__tuple_data`",
        ),
        (
            "import std.tuple.__tuple_get\nunit",
            "Module `std/tuple.eel` does not export `__tuple_get`",
        ),
        ("Tuple", "Variable `Tuple` not found"),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}
