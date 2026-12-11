mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn pulls_are_lazy_replayable_and_short_circuit() {
    let source = SourceFile::new(
        r#"
        import std.iter
        import std.opt.{ some, Option, Some, None }

        let xs = iter.unfold(0, fn(i) {
            if i > 4 { error("pulled past the match"). } else { some((i, i + 1)). }
        }).;
        let evens = xs.filter(fn(n) { n % 2 == 0 }).;
        let Option(Some((0, tail))) = evens.next().;
        let Option(Some(4)) = tail.find(fn(n) { n > 2 }).;
        let [0, 4, 16] = evens.map(fn(n) { n * n })..take(3)..to_array().;
        let poison = iter.Iter(fn() { error("pulled empty prefix"). });
        let Option(None()) = poison.take(0u)..next().;
        let [] = poison.take(-1)..to_array().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn finite_sources_preserve_order_and_exhaustion() {
    let source = SourceFile::new(
        "
        import std
        import std.iter.{ empty, once, range, from }
        import std.opt.{ Option, None }

        let [unit] = once(unit)..take(4u)..to_array().;
        let [] = range(3, -1)..to_array().;
        let [-1, 0, 1] = std.iter.range(-1, 2)..to_array().;
        let Option(None()) = empty()..find(fn(_) { true }).;
        from([4, 2])..fold(0, fn(acc, x) { acc * 10 + x }).
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn arrays_provide_replayable_iterators_without_an_import() {
    let source = SourceFile::new(
        "
        let xs = [4].push_back(2).;
        let cursor = xs.iter().;
        let [4, 2] = cursor.to_array().;
        let [4, 2] = cursor.to_array().;
        let [] = array.Array().iter()..to_array().;
        cursor.fold(0, fn(acc, x) { acc * 10 + x }).
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn from_calls_iter_on_custom_structs() {
    let source = SourceFile::new(
        "
        import std.iter
        import std.iter.once

        let Single = fn(value) {
            let iter = fn() once(value).;
            unit
        };
        let [42] = iter.from(Single(42))..to_array().;
        42
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn from_reports_a_missing_iter_field() {
    let source = SourceFile::new(
        "
        import std.iter

        let Single = fn(value) unit;
        iter.from(Single(42)).
        ",
    );
    assert_failure(&source.run(), "Struct has no field `iter`");
}

#[test]
fn flatten_drains_inner_iterators_in_order_and_on_demand() {
    let source = SourceFile::new(
        r#"
        import std.iter
        import std.opt.{ some, Option, Some }

        let empty = iter.empty().;
        let xs = iter.from([empty, iter.range(1, 3)., empty, iter.once(3)., empty])..flatten().;
        let Option(Some((1, tail))) = xs.next().;
        let [2, 3] = tail.to_array().;
        let [1, 2, 3] = xs.to_array().;

        let poison = iter.Iter(fn() { error("pulled the next outer item"). });
        let outer = iter.Iter(fn() { some((iter.range(40, 42)., poison)). });
        let [40, 41] = outer.flatten()..take(2)..to_array().;
        let [] = poison.flatten()..take(0)..to_array().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn drop_skips_only_the_requested_prefix_on_demand() {
    let source = SourceFile::new(
        r#"
        import std.iter
        import std.opt.{ some, Option, Some }

        let xs = iter.range(0, 4).;
        let [2, 3] = xs.drop(2u)..to_array().;
        let [0, 1, 2, 3] = xs.drop(-1)..to_array().;
        let [] = xs.drop(9u)..to_array().;

        let poison = iter.Iter(fn() { error("pulled too far"). });
        let last = iter.Iter(fn() { some((42, poison)). });
        let first = iter.Iter(fn() { some((0, last)). });
        let [] = poison.drop(1)..take(0)..to_array().;
        let Option(Some((0, _))) = first.drop(0)..next().;
        let Option(Some((42, _))) = first.drop(1)..next().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}
