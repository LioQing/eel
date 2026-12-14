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

#[test]
fn count_last_nth_and_position_use_replayable_zero_based_cursors() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.{ Option, Some, None, some }

        let xs = [4, 2, 4].iter().;
        let 3u = xs.count().;
        let 0u = [].iter()..count().;
        let Option(Some(4)) = xs.last().;
        let Option(Some(unit)) = [unit].iter()..last().;
        let Option(None()) = [].iter()..last().;
        let Option(Some(4)) = xs.nth(0).;
        let Option(Some(2)) = xs.nth(1u).;
        let Option(None()) = xs.nth(3).;
        let Option(Some(0u)) = xs.position(fn(n) { n == 4 }).;
        let Option(None()) = xs.position(fn(n) { n == 0 }).;

        let poison = Iter(fn() error("pulled too far").);
        let tail = Iter(fn() some((42, poison)).);
        let xs = Iter(fn() some((0, tail)).);
        let Option(None()) = poison.nth(-1).;
        let Option(Some(42)) = xs.nth(1).;
        let Option(Some(1u)) = xs.position(fn(n) { n == 42 }).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn step_chain_zip_and_enumerate_adapt_only_the_requested_prefix() {
    let source = SourceFile::new(
        r#"
        import std.iter
        import std.opt.{ Option, Some, some }

        let xs = iter.range(0, 8).;
        let [0, 3, 6] = xs.step_by(3u)..collect(array).;
        let [0, 1] = xs.take(2)..step_by(1)..collect(array).;
        let [(0u, 6), (1u, 7)] = xs.drop(6)..enumerate()..collect(array).;
        let [1, 2, 3] = [1, 2].iter()..chain([3].iter().)..collect(array).;
        let [1, 2] = [1, 2].iter()..chain(iter.empty().)..collect(array).;
        let [(1, 4)] = [1, 2].iter()..zip([4].iter().)..collect(array).;
        let [(1, 4)] = [1].iter()..zip([4, 2].iter().)..collect(array).;

        let poison = iter.Iter(fn() error("pulled too far").);
        let first = iter.Iter(fn() some((42, poison)).);
        let [] = poison.step_by(3)..take(0)..collect(array).;
        let Option(Some((42, _))) = first.step_by(3)..next().;
        let Option(Some((42, _))) = first.chain(poison)..next().;
        let [] = iter.empty()..zip(poison)..collect(array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn cycle_and_intersperse_handle_empty_singleton_and_replayed_tails() {
    let source = SourceFile::new(
        r#"
        import std.iter
        import std.opt.{ Option, Some, some }

        let [] = iter.empty()..cycle()..collect(array).;
        let [] = iter.empty()..intersperse(0)..collect(array).;
        let [1] = iter.once(1)..intersperse(0)..collect(array).;
        let [1, 0, 2, 0, 3] = [1, 2, 3].iter()..intersperse(0)..collect(array).;
        let xs = [1, 2].iter()..cycle().;
        let Option(Some((1, tail))) = xs.next().;
        let [2, 1, 2, 1] = tail.take(4)..collect(array).;
        let [1, 2, 1, 2] = xs.take(4)..collect(array).;

        let poison = iter.Iter(fn() error("pulled while adapting").);
        let second = iter.Iter(fn() some((2, poison)).);
        let first = iter.Iter(fn() some((1, second)).);
        let [] = poison.cycle()..take(0)..collect(array).;
        let [1] = first.cycle()..take(1)..collect(array).;
        let [1, 0, 2] = first.intersperse(0)..take(3)..collect(array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn conditional_adapters_stop_or_skip_at_the_correct_boundary() {
    let source = SourceFile::new(
        r#"
        import std.iter
        import std.opt.{ Option, Some, None, some, none }

        let xs = [1, 2, 3, 1].iter().;
        let [2, 3, 1] = xs.drop_while(fn(n) { n < 2 })..collect(array).;
        let [] = xs.drop_while(fn(_) true)..collect(array).;
        let [-2] = xs.filter_map(fn(n) {
            if n == 2 { some(-2). } else { none(). }
        })..collect(array).;
        let [0, 0, 1] = [0, 1, 2].iter()..flat_map(fn(n) iter.range(0, n).)..collect(array).;
        let Option(None()) = xs.find_map(fn(_) none().).;

        let poison = iter.Iter(fn() error("pulled past stopping item").);
        let stop = iter.Iter(fn() some((2, poison)).);
        let start = iter.Iter(fn() some((1, stop)).);
        let [] = poison.filter_map(some)..take(0)..collect(array).;
        let [] = poison.flat_map(iter.once)..take(0)..collect(array).;
        let [] = poison.take_while(fn(_) true)..take(0)..collect(array).;
        let [] = poison.drop_while(fn(_) true)..take(0)..collect(array).;
        let [] = poison.map_while(some)..take(0)..collect(array).;
        let [1] = start.take_while(fn(n) { n < 2 })..collect(array).;
        let [10] = start.map_while(fn(n) {
            if n < 2 { some(n * 10). } else { none(). }
        })..collect(array).;
        let Option(Some(42)) = start.find_map(fn(n) {
            if n == 2 { some(42). } else { none(). }
        }).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn windows_overlap_and_do_not_pull_ahead_or_map_partial_windows() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.some

        let to_array = fn(Iter(_) as window) window.collect(array).;
        let [[1], [2]] = [1, 2].iter()..map_windows(1u, to_array)..collect(array).;
        let [] = [1].iter()..map_windows(2, fn(_) error("mapped a partial window").)..collect(array).;
        let [] = [].iter()..map_windows(2, fn(_) error("mapped an empty window").)..collect(array).;
        let [[1, 2]] = [1, 2].iter()..map_windows(2, to_array)..collect(array).;

        let [left, right] = [1, 2, 3, 4].iter()..map_windows(3, fn(window) window)..collect(array).;
        let [1] = left.take(1)..collect(array).;
        let [2, 3, 4] = right.collect(array).;
        let [1, 2, 3] = left.collect(array).;

        let poison = Iter(fn() error("pulled too far").);
        let second = Iter(fn() some((2, poison)).);
        let first = Iter(fn() some((1, second)).);
        let [] = poison.map_windows(2, to_array)..take(0)..collect(array).;
        let windows = first.map_windows(2, fn(window) window.sum().).;
        let [3] = windows.take(1)..collect(array).;
        let [3] = windows.take(1)..collect(array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn sizes_for_steps_and_windows_must_be_positive() {
    for (adapter, diagnostic) in [
        ("step_by(0u)", "step_by requires a positive step"),
        ("step_by(-1)", "step_by requires a positive step"),
        (
            "map_windows(0, fn(x) x)",
            "map_windows requires a positive size",
        ),
        (
            "map_windows(-1, fn(x) x)",
            "map_windows requires a positive size",
        ),
    ] {
        let source = SourceFile::new(format!(
            r#"
            import std.iter.Iter

            let poison = Iter(fn() error("pulled while validating a size").);
            poison.{adapter}.
            "#
        ));
        assert_failure(&source.run(), diagnostic);
    }
}

#[test]
fn predicates_short_circuit_and_have_vacuous_empty_results() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.some

        let never = fn(_) error("called an empty predicate").;
        let true = [].iter()..all(never).;
        let false = [].iter()..any(never).;
        let true = [].iter()..none(never).;
        let true = [1, 2].iter()..all(fn(n) { n > 0 }).;
        let true = [1, 2].iter()..none(fn(n) { n == 0 }).;

        let poison = Iter(fn() error("pulled past predicate result").);
        let first = Iter(fn() some((42, poison)).);
        let true = first.any(fn(n) { n == 42 }).;
        let false = first.none(fn(n) { n == 42 }).;
        let false = first.all(fn(n) { n != 42 }).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn reductions_are_left_associative_and_stop_on_failed_binds() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.{ Option, Some, None, some, none }
        import std.res.{ Result, Ok, Err, ok, err }

        let add = fn(a, b) { a + b };
        let never = fn(_, _) error("called the callback without enough items").;
        let xs = [20, 1, 2].iter().;
        let Option(Some(17)) = xs.reduce(fn(a, b) { a - b }).;
        let Option(None()) = [].iter()..reduce(never).;
        let Option(Some(unit)) = [unit].iter()..reduce(never).;
        let Result(Ok(42)) = xs.try_fold(19, fn(a, b) ok(add(a, b).)., ok).;
        let Result(Ok(42)) = [].iter()..try_fold(42, never, ok).;
        let Option(Some(Option(Some(23)))) = xs.try_reduce(fn(a, b) some(add(a, b).)., some).;
        let Result(Ok(Option(None()))) = [].iter()..try_reduce(never, ok).;
        let Result(Ok(Option(Some(unit)))) = [unit].iter()..try_reduce(never, ok).;

        let poison = Iter(fn() error("pulled after a failed bind").);
        let second = Iter(fn() some((2, poison)).);
        let first = Iter(fn() some((1, second)).);
        let Result(Err("stopped")) = first.try_reduce(fn(_, _) err("stopped")., ok).;
        let Option(None()) = second.try_fold(0, fn(_, _) none()., some).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn extrema_unzip_and_arithmetic_cover_empty_inputs_and_ties() {
    let source = SourceFile::new(
        r#"
        import std.opt.{ Option, Some, None }

        let xs = [10, -2, 42, 0].iter().;
        let Option(Some(42)) = xs.max().;
        let Option(Some(-2)) = xs.min().;
        let Option(None()) = [].iter()..max().;
        let Option(None()) = [].iter()..min().;
        let key = fn((_, n)) n;
        let keyed = [("first", 0), ("middle", 5), ("last", 0)].iter().;
        let Option(Some(("last", 0))) = keyed.max_by_key(fn(item) { 0 - key(item). }).;
        let Option(Some(("first", 0))) = keyed.min_by_key(key).;
        let Option(None()) = [].iter()..max_by_key(key).;
        let Option(None()) = [].iter()..min_by_key(key).;

        let ([4, 2], [unit, 5]) = [(4, unit), (2, 5)].iter()..unzip().;
        let ([], []) = [].iter()..unzip().;
        let 0 = [].iter()..sum().;
        let 1 = [].iter()..product().;
        let 42 = [40, -1, 3].iter()..sum().;
        let 42u = [6u, 7u].iter()..product().;
        let 4.5 = [1.5, 3.0].iter()..sum().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}
