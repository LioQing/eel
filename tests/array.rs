mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn alternating_ends_preserve_window_chunk_and_split_boundaries() {
    let source = SourceFile::new(
        r#"
        import std.array.Array
        import std.opt.{ Option, None }

        let xs = [1, 2, 3, 4, 5];
        let windows = xs.windows(3).;
        let 3u = windows.len().;
        let ([3, 4, 5], tail) = windows.next_back()..unwrap().;
        let [[1, 2, 3], [2, 3, 4]] = tail.collect(Array).;
        let 0u = xs.windows(6)..len().;
        let 2u = xs.chunks_exact(2)..len().;
        let [[3, 4], [1, 2]] = xs.chunks_exact(2)..rev()..collect(Array).;
        let runs = [1, 2, 1, 3, 0].chunk_by(fn(x, y) { x < y }).;
        let ([0], a) = runs.next_back()..unwrap().;
        let ([1, 2], b) = a.next()..unwrap().;
        let [[1, 3]] = b.rev()..collect(Array).;
        let parts = [0, 1, 0, 0, 2, 0].split(fn(x) { x == 0 }).;
        let ([], c) = parts.next()..unwrap().;
        let ([], d) = c.next_back()..unwrap().;
        let [[2], [], [1]] = d.rev()..collect(Array).;
        let Option(None()) = [].chunk_by(fn(_, _) true)..next_back().;
        let [[]] = [].split(fn(_) true)..rev()..collect(Array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn persistent_edits_distinguish_positions_from_element_indices() {
    let source = SourceFile::new(
        r#"
        import std.opt.{ Option, None }
        import std.array.Array

        let xs = Array.from_fn(3, fn(i) i.to_int().).;
        let Option(None()) = xs.try_update(-1, fn(_) error("invalid index").).;
        let Option(None()) = xs.try_set(3u, 4).;
        let Option(None()) = xs.try_swap(0, 3).;
        let Option(None()) = xs.try_insert(4, 0).;
        let Option(None()) = xs.try_slice(2, 1).;
        let Option(None()) = xs.try_rotate_right(4).;
        let ([], [0, 1, 2]) = xs.split_at(0).;
        let (1, [0, 3, 2]) = xs.insert(3, 3)..swap_remove(1).;
        let (2, [0, 1]) = xs.remove(2).;
        let [2, 0, 1] = xs.rotate_right(1).;
        let [0, 1, 2] = xs;
        xs.set(1, 42)..get(1)..unwrap().
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn stable_sort_and_search_preserve_ties_and_report_insertion_points() {
    let source = SourceFile::new(
        r#"
        import std.res.{ Result, Ok, Err }
        import std.array.Array

        let key = fn((k, _)) k;
        let xs = [(3, 0), (1, 1), (3, 2)].sort_by_key(key).;
        let [(1, 1), (3, 0), (3, 2)] = xs;
        let Result(Err(1u)) = xs.binary_search_by_key(2, key).;
        let Result(Ok(0u)) = xs.binary_search_by_key(1, key).;
        let 3u = xs.partition_point(fn((k, _)) { k <= 3 }).;
        let [[1, 3], [3, 3]] = xs.map(key)..windows(2)..collect(Array).;
        let [[1], [3, 3]] = xs.map(key)..chunk_by(fn(x, y) { x == y })..collect(Array).;
        let [[1], [], []] = xs.map(key)..split(fn(x) { x == 3 })..collect(Array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn arrays_share_constructor_identity_and_preserve_old_versions() {
    let source = SourceFile::new(
        "
        import std.array.{ ., Array }
        import std.opt.{ Option, Some, None }

        let empty = Array();
        let first = empty.push_back(1).;
        let two = first.push_back(2).;
        let branch = first.push_front(42).;
        let Option(Some((rest, 2))) = two.split_last().;
        let Option(Some((exhausted, 1))) = rest.split_last().;
        let Option(Some((42, [1]))) = branch.split_first().;

        case (array.Array(), empty, rest, exhausted, exhausted.split_last()., exhausted.split_first().) {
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
        import std.array
        let Tag = fn(value) {
            let eq = fn(other) { value == other };
        };
        let items = [1, 42];
        let (true, false, false) = (array.Array().is_empty()., items.is_empty()., [].contains("x").);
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
            "Struct `NoEq` has no field `eq`",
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
        import std.array
        let left = [unit, 42];
        let right = array.Array().push_back(true).;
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
fn array_constructor_rejects_the_old_tag_argument() {
    let source = SourceFile::new("import std.array.Array\nArray(Int)");
    assert_failure(
        &source.run(),
        "Expected 0 arguments for function `Array`, but got 1",
    );
}

#[test]
fn array_helpers_and_storage_are_private() {
    for (program, diagnostic) in [
        (
            "import std.array.__array_push\nunit",
            "Module `std/array.eel` does not export `__array_push`",
        ),
        ("Array", "Variable `Array` not found"),
        ("new", "Variable `new` not found"),
        (
            "import std.array.Array\nlet items = Array().push_back(42).;\nitems.__array_data",
            "Struct `Array` has no field `__array_data`",
        ),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}

#[test]
fn template_comparison_includes_captured_array_contents() {
    let source = SourceFile::new(
        "
        import std.array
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
fn literals_use_the_bundled_constructor_even_when_shadowed() {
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
