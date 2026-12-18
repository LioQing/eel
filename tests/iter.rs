mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn terminal_pipelines_are_reusable_and_stop_before_the_next_callback() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.array.Array
        let xs = Iter.range(1, 9)..map(fn(x) {
            if x > 4 { error("overran take"). } else { x }
        })..filter(fn(x) { x % 2 == 0 })..take(2).;
        let 2u = xs.count().;
        let 6 = xs.sum().;
        let [2, 4] = xs.collect(Array).;
        let (2, tail) = xs.next()..unwrap().;
        let 4 = tail.product().;
        let 0u = [1, 2].iter()..take(1)..filter(fn(_) false)..count().;
        let 2u = "a\r\nb\n".lines()..map(fn(_) unit)..count().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn both_ends_share_the_remaining_items_across_adapters() {
    let source = SourceFile::new(
        r#"
        import std.iter.{ Iter, DoubleEndedIter }
        import std.opt.{ Option, Some, None }
        import std.array.Array

        let xs = [1, 2, 3, 4].iter()..chain(Iter.range_inclusive(5, 7).).
            .filter(fn(x) { x % 2 == 1 })..map(fn(x) { 2 * x }).;
        let Option(Some(DoubleEndedIter(..) as back)) = xs.double_ended;
        let (14, a) = back.next_back()..unwrap().;
        let (2, b) = a.next()..unwrap().;
        let (10, c) = b.next_back()..unwrap().;
        let (6, d) = c.next_back()..unwrap().;
        let Option(None()) = d.next().;
        let Option(None()) = d.next_back().;
        let (2, tail) = xs.rev()..next_back()..unwrap().;
        let [14, 10, 6] = tail.collect(Array).;
        let [2, 6, 10, 14] = xs.rev()..rev()..collect(Array).;
        let 10 = xs.nth_back(1u)..unwrap().;
        let 321 = Iter.range(1, 4)..rfold(0, fn(a, x) { a * 10 + x }).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn exact_size_is_independent_of_reverse_support_and_does_not_pull() {
    let source = SourceFile::new(
        r#"
        import std.iter.{ Iter, ExactSizeIter }
        import std.opt.{ Option, Some, None }

        let poison = fn() error("unexpected pull").;
        let xs = Iter(poison, Option.none()., Option.some(ExactSizeIter(4u)).);
        let ys = xs.drop(1)..map(fn(x) x)..take(8)..enumerate().;
        let Option(None()) = ys.double_ended;
        let Option(Some(ExactSizeIter(3u) as size)) = ys.exact_size;
        let 3u = size.len().;
        let 2u = ys.chunks(2)..len().;
        let 0u = Iter.forward(poison)..take(-1)..len().;
        let Option(None()) = Iter.repeat(1)..exact_size;
        let Option(None()) = Iter.once(1)..filter(fn(_) true)..exact_size;
        let Option(None()) = Iter.range_inclusive(0u, 18446744073709551615u)..exact_size;
        let 7u = Iter.range(-3, 3)..chain(Iter.once_with(poison).)..rev()..len().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn sized_adapters_keep_front_alignment_across_mixed_pulls() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.{ Option, None }
        import std.array.Array

        let xs = Iter.range(0, 15)..drop(2)..take(11)..step_by(3)..enumerate().;
        let 4u = xs.len().;
        let ((0u, 2), a) = xs.next()..unwrap().;
        let ((3u, 11), b) = a.next_back()..unwrap().;
        let 2u = b.len().;
        let [(2u, 8), (1u, 5)] = b.rev()..collect(Array).;
        let pairs = Iter.range(1, 6)..zip(Iter.range(6, 9).).;
        let ((3, 8), rest) = pairs.next_back()..unwrap().;
        let [(1, 6), (2, 7)] = rest.collect(Array).;
        let chunks = Iter.range(1, 9)..chunks(3).;
        let ([7, 8], c) = chunks.next_back()..unwrap().;
        let ([1, 2, 3], d) = c.next()..unwrap().;
        let ([4, 5, 6], end) = d.next_back()..unwrap().;
        let 0u = end.len().;
        let Option(None()) = end.next_back().;
        let Option(None()) = Iter.once_with(fn() error("skipped").)..drop(2)..next_back().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn reverse_search_and_try_fold_short_circuit_without_pulling_the_front() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.opt.{ Option, None }

        let poison = Iter.once_with(fn() error("pulled past the match").).;
        let xs = poison.chain(Iter.repeat_n(7, 2).).;
        let 7 = xs.rfind(fn(x) { x == 7 })..unwrap().;
        let Option(None()) = xs.try_rfold(0, fn(_, _) Option.none()., Option.some).;
        let 9 = Iter.repeat(9)..nth_back(3)..unwrap().;
        let Option(None()) = Iter.range(0u, 0u)..next_back().;
        let Option(None()) = xs.chain(Iter.forward(Option.none).)..double_ended;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn unsupported_back_pull_is_distinct_from_exhaustion() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        Iter.unfold(unit, fn(_) error("pulled front").)..next_back().
        "#,
    );
    assert_failure(&source.run(), "iterator is not double-ended");
}

#[test]
fn scan_stops_at_none_and_combinatorics_preserve_input_order() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.array.Array

        let xs = Iter.range_inclusive(1u, 3u).;
        let [1u, 3u] = xs.scan(0u, fn(s, x) { (x < 3u).then_some((s + x, s + x)). })..collect(Array).;
        let [[1u, 2u], [1u, 3u], [2u, 3u]] = xs.combinations(2)..collect(Array).;
        let 6u = xs.permutations(2)..count().;
        let [[]] = Iter.empty()..combinations(0)..collect(Array).;
        let [[1u, 2u], [3u]] = xs.chunks(2)..collect(Array).;
        let [1, 2] = [1, 1, 2, 1].iter()..unique()..collect(Array).;
        let 2u = Iter.repeat_n(1, 2)..counts()..get(1)..unwrap().;
        let [1, 3] = [1, 2, 3].iter()..group_by(fn(x) { x % 2 })..get(1)..unwrap().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn pulls_are_lazy_replayable_and_short_circuit() {
    let source = SourceFile::new(
        r#"
        import std
        import std.iter
        import std.opt.{ Option, Some, None }

        let xs = iter.Iter.unfold(0, fn(i) {
            if i > 4 { error("pulled past the match"). } else { Option.some((i, i + 1)). }
        }).;
        let evens = xs.filter(fn(n) { n % 2 == 0 }).;
        let Option(Some((0, tail))) = evens.next().;
        let Option(Some(4)) = tail.find(fn(n) { n > 2 }).;
        let [0, 4, 16] = evens.map(fn(n) { n * n })..take(3)..collect(std.array.Array).;
        let poison = iter.Iter.forward(fn() { error("pulled empty prefix"). }).;
        let Option(None()) = poison.take(0u)..next().;
        let [] = poison.take(-1)..collect(std.array.Array).;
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
        import std.iter.Iter
        import std.opt.{ Option, None }

        let [unit] = Iter.once(unit)..take(4u)..collect(std.array.Array).;
        let [] = Iter.range(3, -1)..collect(std.array.Array).;
        let [-1, 0, 1] = std.array.Array.from_iter(std.iter.Iter.range(-1, 2).).;
        let Option(None()) = Iter.empty()..find(fn(_) { true }).;
        [4, 2].iter()..fold(0, fn(acc, x) { acc * 10 + x }).
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn repeat_yields_the_same_value_in_replayable_prefixes() {
    let source = SourceFile::new(
        "
        import std
        import std.array
        import std.opt.{ Option, Some }

        let xs = std.iter.Iter.repeat(unit).;
        let Option(Some((unit, tail))) = xs.next().;
        let [unit, unit, unit] = tail.take(3u)..collect(array.Array).;
        let [unit, unit] = xs.take(2)..collect(array.Array).;
        let [] = xs.take(0)..collect(array.Array).;
        42
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn array_iterators_are_replayable() {
    let source = SourceFile::new(
        "
        import std.array
        let xs = [4].push_back(2).;
        let cursor = xs.iter().;
        let [4, 2] = cursor.collect(array.Array).;
        let [4, 2] = cursor.collect(array.Array).;
        let [] = array.Array().iter()..collect(array.Array).;
        cursor.fold(0, fn(acc, x) { acc * 10 + x }).
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn custom_structs_can_provide_iter() {
    let source = SourceFile::new(
        "
        import std.array
        import std.iter.Iter

        let Single = fn(value) {
            let iter = fn() Iter.once(value).;
        };
        let [42] = Single(42).iter()..collect(array.Array).;
        42
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn collect_calls_from_iter_on_custom_structs() {
    let source = SourceFile::new(
        "
        import std.iter

        let Digits = fn(base) {
            let from_iter = fn(iter.Iter(..) as cursor) cursor.fold(0, fn(acc, x) { acc * base + x }).;
        };
        [4, 2].iter()..collect(Digits(10)).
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
        let poison = iter.Iter.forward(fn() { error("pulled before finding from_iter"). }).;
        poison.collect(Target()).
        "#,
    );
    assert_failure(&source.run(), "Struct `Target` has no field `from_iter`");
}

#[test]
fn try_collect_calls_try_from_iter_on_a_custom_constructor() {
    let source = SourceFile::new(
        "
        import std.iter.Iter
        import std.res.{ Result, Ok }

        let {
            Digits = fn(value) unit;
            Digits = mod {
                let try_from_iter = fn(Iter(..) as cursor) {
                    Result.ok(Digits(cursor.fold(0, fn(acc, x) { acc * 10 + x }).)).
                };
            }
        }
        let Result(Ok(Digits(n))) = [4, 2].iter()..try_collect(Digits).;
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
        };
        let poison = Iter.forward(fn() { error("pulled before finding try_from_iter"). }).;
        poison.try_collect(Target()).
        "#,
    );
    assert_failure(
        &source.run(),
        "Struct `Target` has no field `try_from_iter`",
    );
}

#[test]
fn sequence_collects_payloads_using_only_bind_and_pure() {
    let source = SourceFile::new(
        "
        import std.res.{ Result, Ok }

        let Identity = fn(value) {
            let bind = fn(next) next(value).;
        };
        let identity = fn(value) Identity(value);
        let Identity([4, 2]) = [Identity(4), Identity(2)].iter()..sequence(identity).;
        let Result(Ok([])) = [].iter()..sequence(Result.ok).;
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
        import std.opt.{ Option, None }
        import std.res.{ Result, Err }

        let poison = Iter.forward(fn() { error("pulled past a short circuit"). }).;
        let failure = Iter.forward(fn() Option.some((Result.err("first")., poison)).).;
        let results = Iter.forward(fn() Option.some((Result.ok(4)., failure)).).;
        let Result(Err("first")) = results.sequence(Result.ok).;

        let absent = Iter.forward(fn() Option.some((Option.none()., poison)).).;
        let Option(None()) = absent.sequence(Option.some).;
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
        import std.io
        import std.opt.Option

        let poison = Iter.forward(fn() { error("pulled the tail before running the action"). }).;
        let cursor = Iter.forward(fn() Option.some((io.Io.return(unit)., poison)).).;
        let unused = cursor.sequence(io.Io.return).;

        let actions = [4, 2].iter()..map(fn(n) {
            io.Io.println(n).;
            io.Io.return(n).
        }).;
        let [4, 2] <- actions.sequence(io.Io.return).;
        io.Io.return(42).
        "#,
    );
    assert_exit(&source.run(), 42, "4\n2\n", "");
}

#[test]
fn flatten_drains_inner_iterators_in_order_and_on_demand() {
    let source = SourceFile::new(
        r#"
        import std.array
        import std.iter
        import std.opt.{ Option, Some }

        let empty = iter.Iter.empty().;
        let xs = [empty, iter.Iter.range(1, 3)., empty, iter.Iter.once(3)., empty].iter()..flatten().;
        let Option(Some((1, tail))) = xs.next().;
        let [2, 3] = tail.collect(array.Array).;
        let [1, 2, 3] = xs.collect(array.Array).;

        let poison = iter.Iter.forward(fn() { error("pulled the next outer item"). }).;
        let outer = iter.Iter.forward(fn() { Option.some((iter.Iter.range(40, 42)., poison)). }).;
        let [40, 41] = outer.flatten()..take(2)..collect(array.Array).;
        let [] = poison.flatten()..take(0)..collect(array.Array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn drop_skips_only_the_requested_prefix_on_demand() {
    let source = SourceFile::new(
        r#"
        import std.array
        import std.iter
        import std.opt.{ Option, Some }

        let xs = iter.Iter.range(0, 4).;
        let [2, 3] = xs.drop(2u)..collect(array.Array).;
        let [0, 1, 2, 3] = xs.drop(-1)..collect(array.Array).;
        let [] = xs.drop(9u)..collect(array.Array).;

        let poison = iter.Iter.forward(fn() { error("pulled too far"). }).;
        let last = iter.Iter.forward(fn() { Option.some((42, poison)). }).;
        let first = iter.Iter.forward(fn() { Option.some((0, last)). }).;
        let [] = poison.drop(1)..take(0)..collect(array.Array).;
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
        import std.opt.{ Option, Some, None }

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

        let poison = Iter.forward(fn() error("pulled too far").).;
        let tail = Iter.forward(fn() Option.some((42, poison)).).;
        let xs = Iter.forward(fn() Option.some((0, tail)).).;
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
        import std.array
        import std.iter
        import std.opt.{ Option, Some }

        let xs = iter.Iter.range(0, 8).;
        let [0, 3, 6] = xs.step_by(3u)..collect(array.Array).;
        let [0, 1] = xs.take(2)..step_by(1)..collect(array.Array).;
        let [(0u, 6), (1u, 7)] = xs.drop(6)..enumerate()..collect(array.Array).;
        let [1, 2, 3] = [1, 2].iter()..chain([3].iter().)..collect(array.Array).;
        let [1, 2] = [1, 2].iter()..chain(iter.Iter.empty().)..collect(array.Array).;
        let [(1, 4)] = [1, 2].iter()..zip([4].iter().)..collect(array.Array).;
        let [(1, 4)] = [1].iter()..zip([4, 2].iter().)..collect(array.Array).;

        let poison = iter.Iter.forward(fn() error("pulled too far").).;
        let first = iter.Iter.forward(fn() Option.some((42, poison)).).;
        let [] = poison.step_by(3)..take(0)..collect(array.Array).;
        let Option(Some((42, _))) = first.step_by(3)..next().;
        let Option(Some((42, _))) = first.chain(poison)..next().;
        let [] = iter.Iter.empty()..zip(poison)..collect(array.Array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn cycle_and_intersperse_handle_empty_singleton_and_replayed_tails() {
    let source = SourceFile::new(
        r#"
        import std.array
        import std.iter
        import std.opt.{ Option, Some }

        let [] = iter.Iter.empty()..cycle()..collect(array.Array).;
        let [] = iter.Iter.empty()..intersperse(0)..collect(array.Array).;
        let [1] = iter.Iter.once(1)..intersperse(0)..collect(array.Array).;
        let [1, 0, 2, 0, 3] = [1, 2, 3].iter()..intersperse(0)..collect(array.Array).;
        let xs = [1, 2].iter()..cycle().;
        let Option(Some((1, tail))) = xs.next().;
        let [2, 1, 2, 1] = tail.take(4)..collect(array.Array).;
        let [1, 2, 1, 2] = xs.take(4)..collect(array.Array).;

        let poison = iter.Iter.forward(fn() error("pulled while adapting").).;
        let second = iter.Iter.forward(fn() Option.some((2, poison)).).;
        let first = iter.Iter.forward(fn() Option.some((1, second)).).;
        let [] = poison.cycle()..take(0)..collect(array.Array).;
        let [1] = first.cycle()..take(1)..collect(array.Array).;
        let [1, 0, 2] = first.intersperse(0)..take(3)..collect(array.Array).;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn conditional_adapters_stop_or_skip_at_the_correct_boundary() {
    let source = SourceFile::new(
        r#"
        import std.array
        import std.iter
        import std.opt.{ Option, Some, None }

        let xs = [1, 2, 3, 1].iter().;
        let [2, 3, 1] = xs.drop_while(fn(n) { n < 2 })..collect(array.Array).;
        let [] = xs.drop_while(fn(_) true)..collect(array.Array).;
        let [-2] = xs.filter_map(fn(n) {
            if n == 2 { Option.some(-2). } else { Option.none(). }
        })..collect(array.Array).;
        let [0, 0, 1] = [0, 1, 2].iter()..flat_map(fn(n) iter.Iter.range(0, n).)..collect(array.Array).;
        let Option(None()) = xs.find_map(fn(_) Option.none().).;

        let poison = iter.Iter.forward(fn() error("pulled past stopping item").).;
        let stop = iter.Iter.forward(fn() Option.some((2, poison)).).;
        let start = iter.Iter.forward(fn() Option.some((1, stop)).).;
        let [] = poison.filter_map(Option.some)..take(0)..collect(array.Array).;
        let [] = poison.flat_map(iter.Iter.once)..take(0)..collect(array.Array).;
        let [] = poison.take_while(fn(_) true)..take(0)..collect(array.Array).;
        let [] = poison.drop_while(fn(_) true)..take(0)..collect(array.Array).;
        let [] = poison.map_while(Option.some)..take(0)..collect(array.Array).;
        let [1] = start.take_while(fn(n) { n < 2 })..collect(array.Array).;
        let [10] = start.map_while(fn(n) {
            if n < 2 { Option.some(n * 10). } else { Option.none(). }
        })..collect(array.Array).;
        let Option(Some(42)) = start.find_map(fn(n) {
            if n == 2 { Option.some(42). } else { Option.none(). }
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
        import std.array
        import std.iter.Iter
        import std.opt.Option

        let to_array = fn(Iter(..) as window) window.collect(array.Array).;
        let [[1], [2]] = [1, 2].iter()..map_windows(1u, to_array)..collect(array.Array).;
        let [] = [1].iter()..map_windows(2, fn(_) error("mapped a partial window").)..collect(array.Array).;
        let [] = [].iter()..map_windows(2, fn(_) error("mapped an empty window").)..collect(array.Array).;
        let [[1, 2]] = [1, 2].iter()..map_windows(2, to_array)..collect(array.Array).;

        let [left, right] = [1, 2, 3, 4].iter()..map_windows(3, fn(window) window)..collect(array.Array).;
        let [1] = left.take(1)..collect(array.Array).;
        let [2, 3, 4] = right.collect(array.Array).;
        let [1, 2, 3] = left.collect(array.Array).;

        let poison = Iter.forward(fn() error("pulled too far").).;
        let second = Iter.forward(fn() Option.some((2, poison)).).;
        let first = Iter.forward(fn() Option.some((1, second)).).;
        let [] = poison.map_windows(2, to_array)..take(0)..collect(array.Array).;
        let windows = first.map_windows(2, fn(window) window.sum().).;
        let [3] = windows.take(1)..collect(array.Array).;
        let [3] = windows.take(1)..collect(array.Array).;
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

            let poison = Iter.forward(fn() error("pulled while validating a size").).;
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
        import std.opt.Option

        let never = fn(_) error("called an empty predicate").;
        let true = [].iter()..all(never).;
        let false = [].iter()..any(never).;
        let true = [].iter()..none(never).;
        let true = [1, 2].iter()..all(fn(n) { n > 0 }).;
        let true = [1, 2].iter()..none(fn(n) { n == 0 }).;

        let poison = Iter.forward(fn() error("pulled past predicate result").).;
        let first = Iter.forward(fn() Option.some((42, poison)).).;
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
        import std.opt.{ Option, Some, None }
        import std.res.{ Result, Ok, Err }

        let add = fn(a, b) { a + b };
        let never = fn(_, _) error("called the callback without enough items").;
        let xs = [20, 1, 2].iter().;
        let Option(Some(17)) = xs.reduce(fn(a, b) { a - b }).;
        let Option(None()) = [].iter()..reduce(never).;
        let Option(Some(unit)) = [unit].iter()..reduce(never).;
        let Result(Ok(42)) = xs.try_fold(19, fn(a, b) Result.ok(add(a, b).)., Result.ok).;
        let Result(Ok(42)) = [].iter()..try_fold(42, never, Result.ok).;
        let Option(Some(Option(Some(23)))) = xs.try_reduce(fn(a, b) Option.some(add(a, b).)., Option.some).;
        let Result(Ok(Option(None()))) = [].iter()..try_reduce(never, Result.ok).;
        let Result(Ok(Option(Some(unit)))) = [unit].iter()..try_reduce(never, Result.ok).;

        let poison = Iter.forward(fn() error("pulled after a failed bind").).;
        let second = Iter.forward(fn() Option.some((2, poison)).).;
        let first = Iter.forward(fn() Option.some((1, second)).).;
        let Result(Err("stopped")) = first.try_reduce(fn(_, _) Result.err("stopped")., Result.ok).;
        let Option(None()) = second.try_fold(0, fn(_, _) Option.none()., Option.some).;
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
        let compare = fn((_, a), (_, b)) a.cmp(b).;
        let Option(Some(("last", 0))) = keyed.max_by(fn(a, b) compare(b, a).).;
        let Option(Some(("first", 0))) = keyed.min_by(compare).;
        let Option(None()) = [].iter()..max_by(compare).;
        let Option(None()) = [].iter()..min_by(compare).;
        let Option(Some(42)) = [42].iter()..min_by(fn(_, _) error("unexpected comparison").).;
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
