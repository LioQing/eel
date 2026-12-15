mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn arrays_share_constructor_identity_and_preserve_old_versions() {
    let source = SourceFile::new(
        "
        import std.array.Array
        import std.opt.{ Option, Some, None }

        let empty = Array.new().;
        let first = empty.push_back(1).;
        let two = first.push_back(2).;
        let branch = first.push_front(42).;
        let Option(Some((rest, 2))) = two.split_last().;
        let Option(Some((exhausted, 1))) = rest.split_last().;
        let Option(Some((42, [1]))) = branch.split_first().;

        case (array.Array.new()., empty, rest, exhausted, exhausted.split_last()., exhausted.split_first().) {
            (Array(), Array(), Array(), Array(), Option(None()), Option(None())) =>
                case (empty.len()., first, two, branch, rest.len()., exhausted.len().) {
                    (0u, [1], [1, 2], [42, 1], 1u, 0u) => 42
                }
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn array_splits_distinguish_unit_from_absence() {
    let source = SourceFile::new(
        "
        import std
        import std.opt.{ Option, Some, None }

        let mixed = std.array.Array().push_back(42)..push_back(true)..push_back(unit).;
        case (mixed.split_last()., [unit].split_first()., [].split_last().) {
            (Option(Some(([answer, true], unit))), Option(Some((unit, []))), Option(None())) => answer
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn array_reads_and_slices_with_clamped_counts() {
    let source = SourceFile::new(
        "
        import std.opt.{ Option, Some, None }

        let items = [unit, 42, true];
        let (Option(Some(unit)), Option(Some(true)), Option(Some(42))) =
            (items.first()., items.last()., items.get(1u).);
        let (Option(None()), Option(None()), Option(None()), Option(None())) =
            ([].first()., [].last()., items.get(-1)., items.get(3).);
        let ([unit, 42], [42, true], [], [unit, 42, true], [unit, 42, true], [], []) =
            (items.take(2)., items.drop(1u)., items.take(-1)., items.drop(-1).,
             items.take(18446744073709551615u)., items.drop(18446744073709551615u)., [].drop(1).);
        42
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn array_checks_emptiness_and_contains_uses_element_eq() {
    let source = SourceFile::new(
        r#"
        let Tag = fn(value) {
            let eq = fn(other) { value == other };
        };
        let items = [1, 42];
        let (true, false, false) = (array.Array.new()..is_empty()., items.is_empty()., [].contains("x").);
        let (true, false) = (items.contains(42)., items.contains(7).);
        let NoEq = fn() unit;
        let true = [Tag(1), Tag(42), NoEq()].contains(42).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn array_contains_propagates_equality_errors() {
    for (program, diagnostic) in [
        (
            "let NoEq = fn() unit; [NoEq()].contains(NoEq()).",
            "Struct has no field `eq`",
        ),
        (
            "[42].contains(42u).",
            "Pattern Int() as b did not match value 42u",
        ),
        (
            "let Tag = fn(eq) unit; [Tag(fn(_) 1)].contains(1).",
            "Expected a boolean condition, but got 1",
        ),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}

#[test]
fn array_concat_preserves_order_and_the_original_arrays() {
    let source = SourceFile::new(
        r#"
        let left = [unit, 42];
        let right = array.Array.new()..push_back(true).;
        let joined = left.concat(right).;
        let ([unit, 42, true], [unit, 42], [true], [unit, 42, true], [unit, 42, true]) =
            (joined, left, right, [].concat(joined)., joined.concat([]).);
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn array_concat_requires_an_array_at_application() {
    let source = SourceFile::new("[].concat(unit)");
    assert_failure(
        &source.run(),
        "Pattern Array() as other did not match value unit",
    );
}

#[test]
fn array_repeat_preserves_elements_and_order() {
    let source = SourceFile::new(
        "
        let items = [unit, 42, true];
        let [unit, 42, true, unit, 42, true] = items.repeat(2u).;
        let [unit, 42, true] = items.repeat(1).;
        let [unit, 42, true] = items;
        let ([], [], []) = (items.repeat(0u)., items.repeat(-2)., [].repeat(18446744073709551615u).);
        42
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn array_repeat_rejects_non_integer_counts_and_oversized_results() {
    for (program, diagnostic) in [
        ("[].repeat(true)", "did not match value true"),
        (
            "[unit].repeat(18446744073709551615u).",
            "Repeated array is too large",
        ),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}

#[test]
fn array_constructors_reject_the_old_tag_argument() {
    for (program, diagnostic) in [
        (
            "array.Array(Int)",
            "Expected 0 arguments for function `Array`, but got 1",
        ),
        (
            "array.Array.new(#{Int()})",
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
            "import std.array.__array_push\nunit",
            "Module does not export `__array_push`",
        ),
        ("Array", "Variable `Array` not found"),
        ("new", "Variable `new` not found"),
        (
            "let items = array.Array().push_back(42).;\nitems.__array_data",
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
        let same = array.Array().push_back(1).;
        let different = [2];
        let T = Tag(first).;
        let U = Tag(same).;
        let V = Tag(different).;

        case (U, V) {
            (#T, #T) => 0,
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
        let items = array.Array().push_back(42)..push_back(unit).;
        io.Io.println(items).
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
            [true, 40 + 2, unit,].push_back(false).
        };
        let (rest, last) = values.split_last()..unwrap().;
        case (values, rest, last) {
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
        let [1, .. as middle, 4] = values;
        let (rest, last) = middle.split_last()..unwrap().;
        case (middle, rest, values.len().) {
            (Array(), [first], 4u) => { first + last }
            _ => 0
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}
