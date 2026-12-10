mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn arrays_share_constructor_identity_and_preserve_old_versions() {
    let source = SourceFile::new(
        "
        import std.array.{ Array, new }
        import std.opt.{ Option, Some, None }

        let empty = new().;
        let first = empty.append(1).;
        let two = first.append(2).;
        let branch = first.append(42).;
        let (last, rest) = two.pop().;
        let (only, exhausted) = rest.pop().;
        let (absent, still_empty) = exhausted.pop().;
        let (other, _) = branch.pop().;

        case (array.new()., empty, rest, still_empty, last, only, absent, other) {
            (Array(), Array(), Array(), Array(),
             Option(Some(2)), Option(Some(1)), Option(None()), Option(Some(42))) =>
                case (empty.len()., first.len()., two.len()., rest.len()., still_empty.len().) {
                    (0u, 1u, 2u, 1u, 0u) => 42
                }
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn appending_accepts_mixed_values_and_popping_distinguishes_unit_from_absence() {
    let source = SourceFile::new(
        "
        import std
        import std.opt.{ Option, Some, None }

        let mixed = std.array.Array().append(42)..append(true)..append(unit).;
        let (last, rest) = mixed.pop().;
        let (missing, empty) = array.Array().pop().;
        case (last, rest, missing, empty) {
            (Option(Some(unit)), [answer, true], Option(None()), []) => answer
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn array_constructors_reject_the_old_tag_argument() {
    for (program, diagnostic) in [
        (
            "array.Array(Int)",
            "Expected 0 arguments for function `Array`, but got 1",
        ),
        (
            "array.new(#{Int()})",
            "Expected 0 arguments for function `new`, but got 1",
        ),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}

#[test]
fn array_helpers_and_storage_are_private() {
    for (program, diagnostic) in [
        (
            "import std.array.__array_append\nunit",
            "Module does not export `__array_append`",
        ),
        ("Array", "Variable `Array` not found"),
        ("new", "Variable `new` not found"),
        (
            "let items = array.Array().append(42).;\nitems.__array_data",
            "Struct has no field `__array_data`",
        ),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}

#[test]
fn template_comparison_includes_captured_array_contents() {
    let source = SourceFile::new(
        "
        let nonempty = fn(values) { values.len(). > 0u };
        let Tag = fn(values) #(x) x if { nonempty(values). };
        let first = [1];
        let same = array.Array().append(1).;
        let different = [2];
        let T = Tag(first).;
        let U = Tag(same).;
        let V = Tag(different).;

        case (U, V) {
            (#T, #T) => 0;
            (#T, _) => 42
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn prints_elements_in_brackets() {
    let source = SourceFile::new(
        "
        let items = array.Array().append(42)..append(unit).;
        io.print(items).
        ",
    );
    assert_exit(&source.run(), 0, "[42, unit]\n", "");
}

#[test]
fn literals_use_the_prelude_constructor_even_when_shadowed() {
    let source = SourceFile::new(
        "
        import std.array.Array

        let values = {
            let Array = unit;
            let array = unit;
            [true, 40 + 2, unit,].append(false).
        };
        let (last, rest) = values.pop().;
        case (values, rest, last.unwrap().) {
            (Array(), [true, answer, unit], false) => answer
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn named_rest_keeps_array_identity_and_methods() {
    let source = SourceFile::new(
        "
        import std.array.Array

        let values = [1, 20, 22, 4];
        let [1, middle @ .., 4] = values;
        let (last, rest) = middle.pop().;
        case (middle, rest, values.len().) {
            (Array(), [first], 4u) => { first + last.unwrap(). }
            _ => 0
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}
