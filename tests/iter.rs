mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn pulls_are_lazy_replayable_and_short_circuit() {
    let source = SourceFile::new(
        r#"
        import std
        import std.iter
        import std.opt.{ some, Option, Some, None }

        let xs = iter.unfold(0, fn(i) {
            if i > 4 { error("pulled past the match"). } else { some((i, i + 1)). }
        }).;
        let evens = xs.filter(fn(n) { n % 2 == 0 }).;
        let Option(Some((0, tail))) = evens.next().;
        let Option(Some(4)) = tail.find(fn(n) { n > 2 }).;
        let [0, 4, 16] = evens.map(fn(n) { n * n })..take(3)..collect(std.array).;
        let poison = iter.Iter(fn() { error("pulled empty prefix"). });
        let Option(None()) = poison.take(0u)..next().;
        let [] = poison.take(-1)..collect(std.array).;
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

        let [unit] = once(unit)..take(4u)..collect(std.array).;
        let [] = range(3, -1)..collect(std.array).;
        let [-1, 0, 1] = std.array.from_iter(std.iter.range(-1, 2).).;
        let Option(None()) = empty()..find(fn(_) { true }).;
        from([4, 2])..fold(0, fn(acc, x) { acc * 10 + x }).
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn repeat_yields_the_same_value_in_replayable_prefixes() {
    let source = SourceFile::new(
        "
        import std
        import std.opt.{ Option, Some }

        let xs = std.iter.repeat(unit).;
        let Option(Some((unit, tail))) = xs.next().;
        let [unit, unit, unit] = tail.take(3u)..collect(array).;
        let [unit, unit] = xs.take(2)..collect(array).;
        let [] = xs.take(0)..collect(array).;
        42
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
        let [4, 2] = cursor.collect(array).;
        let [4, 2] = cursor.collect(array).;
        let [] = array.Array().iter()..collect(array).;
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
        let [42] = iter.from(Single(42))..collect(array).;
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
fn collect_calls_from_iter_on_custom_structs() {
    let source = SourceFile::new(
        "
        import std.iter

        let Digits = fn(base) {
            let from_iter = fn(iter.Iter(_) as cursor) cursor.fold(0, fn(acc, x) { acc * base + x }).;
            unit
        };
        iter.from([4, 2])..collect(Digits(10)).
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn collect_reports_a_missing_from_iter_field_without_pulling() {
    let source = SourceFile::new(
        r#"
        import std.iter

        let Target = fn() unit;
        let poison = iter.Iter(fn() { error("pulled before finding from_iter"). });
        poison.collect(Target()).
        "#,
    );
    assert_failure(&source.run(), "Struct has no field `from_iter`");
}

#[test]
fn try_collect_calls_try_from_iter_on_custom_targets() {
    let source = SourceFile::new(
        "
        import std.iter.Iter
        import std.res.{ Result, Ok, ok }

        let Digits = fn(base) {
            let try_from_iter = fn(Iter(_) as cursor) ok(cursor.fold(0, fn(acc, x) { acc * base + x }).).;
            unit
        };
        let Result(Ok(n)) = [4, 2].iter()..try_collect(Digits(10)).;
        n
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn try_collect_reports_a_missing_try_from_iter_field_without_pulling() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter

        let Target = fn() {
            let from_iter = fn(_) error("fell back to from_iter").;
            unit
        };
        let poison = Iter(fn() { error("pulled before finding try_from_iter"). });
        poison.try_collect(Target()).
        "#,
    );
    assert_failure(&source.run(), "Struct has no field `try_from_iter`");
}

#[test]
fn sequence_collects_payloads_using_only_bind_and_pure() {
    let source = SourceFile::new(
        "
        import std.res.{ Result, Ok, ok }

        let Identity = fn(value) {
            let bind = fn(next) next(value).;
            unit
        };
        let identity = fn(value) Identity(value);
        let Identity([4, 2]) = [Identity(4), Identity(2)].iter()..sequence(identity).;
        let Result(Ok([])) = [].iter()..sequence(ok).;
        42
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn sequence_does_not_pull_past_err_or_none() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.{ Option, None, some, none }
        import std.res.{ Result, Err, ok, err }

        let poison = Iter(fn() { error("pulled past a short circuit"). });
        let failure = Iter(fn() some((err("first")., poison)).);
        let results = Iter(fn() some((ok(4)., failure)).);
        let Result(Err("first")) = results.sequence(ok).;

        let absent = Iter(fn() some((none()., poison)).);
        let Option(None()) = absent.sequence(some).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn sequence_runs_io_actions_in_order_and_defers_pulling_the_tail() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.some

        let poison = Iter(fn() { error("pulled the tail before running the action"). });
        let cursor = Iter(fn() some((io.return(unit)., poison)).);
        let unused = cursor.sequence(io.return).;

        let actions = [4, 2].iter()..map(fn(n) {
            let _ <- io.print(n).;
            io.return(n).
        }).;
        let [4, 2] <- actions.sequence(io.return).;
        io.return(42).
        "#,
    );
    assert_exit(&source.run(), 42, "4\n2\n", "");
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
        let [2, 3] = tail.collect(array).;
        let [1, 2, 3] = xs.collect(array).;

        let poison = iter.Iter(fn() { error("pulled the next outer item"). });
        let outer = iter.Iter(fn() { some((iter.range(40, 42)., poison)). });
        let [40, 41] = outer.flatten()..take(2)..collect(array).;
        let [] = poison.flatten()..take(0)..collect(array).;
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
        let [2, 3] = xs.drop(2u)..collect(array).;
        let [0, 1, 2, 3] = xs.drop(-1)..collect(array).;
        let [] = xs.drop(9u)..collect(array).;

        let poison = iter.Iter(fn() { error("pulled too far"). });
        let last = iter.Iter(fn() { some((42, poison)). });
        let first = iter.Iter(fn() { some((0, last)). });
        let [] = poison.drop(1)..take(0)..collect(array).;
        let Option(Some((0, _))) = first.drop(0)..next().;
        let Option(Some((42, _))) = first.drop(1)..next().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}
