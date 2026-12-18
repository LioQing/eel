mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn counting_builds_persistent_maps_with_structural_keys() {
    let source = SourceFile::new(
        r#"
        import std.iter.Iter
        import std.array.Array
        let xs = ["a", "b", "a"].iter().;
        let counts = xs.counts_by(fn(x) { (x, [1]) }).;
        let 2u = counts.len().;
        let key = ("a", [1]);
        let 9u = counts.insert(key, 9u)..get(key)..unwrap().;
        let 2u = counts.get(key)..unwrap().;
        let ["a", "b", "a"] = xs.collect(Array).;
        let true = Iter.empty()..counts()..is_empty().;
        let 3u = Iter.repeat(unit)..take(3)..counts()..get(unit)..unwrap().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn ordered_ranges_share_native_key_order_and_preserve_the_source() {
    let source = SourceFile::new(
        r#"
        import std.collections.{ TreeSet, TreeMap, Deque, Set }
        import std.array.Array

        let tree = [3, 1, 2, "a"].iter()..collect(TreeSet).;
        let [2, 3] = tree.range(2, "a")..collect(Array).;
        let "a" = tree.upper_bound(3)..unwrap().;
        let (left, right) = tree.split_off(3).;
        let [1, 2] = left.to_array().;
        let [3, "a"] = right.to_array().;
        let 4u = tree.len().;
        let m = TreeMap().insert(2, 1)..upsert(2, 0, fn(x) { x + 1 }).;
        let ((2, 2), rest) = m.pop_first()..unwrap().;
        let true = rest.is_empty().;
        let a = [1, 2].iter()..collect(Set).;
        let b = [2, 3].iter()..collect(Set).;
        let [2] = a.intersection(b)..to_array().;
        let d = [1, 2].iter()..collect(Deque).;
        let [3, 2, 1] = d.push_front(0)..swap(0, 2)..set(2, 3)..reverse()..swap(1, 2)..to_array().;
        let true = d.try_remove(2)..is_none().;
        let (1, tail) = d.rotate_left(1)..remove(1).;
        let [2] = tail.to_array().;
        42
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn hash_collections_use_structural_keys_and_keep_old_versions() {
    let source = SourceFile::new(
        r#"
        import std
        import std.collections.{ Map, Set }
        import std.opt.{ Option, Some, None }

        let original = std.collections.Map().insert(("a", [1]), unit).;
        let updated = original.insert(("a", [1]), 42).;
        let Map() as empty = updated.remove(("a", [1])).;
        let Option(Some(unit)) = original.get(("a", [1])).;
        let Option(None()) = empty.get(("a", [1])).;
        let (true, 1u, true) = (empty.is_empty()., updated.len()., updated.contains_key(("a", [1])).);
        let set = [1, 1u, 1, -0.0, 0.0].iter()..collect(Set).;
        let (3u, true, false) = (set.len()., set.contains(1)., set.remove(1)..contains(1).);
        updated.get(("a", [1]))..unwrap().
        "#,
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn trees_iterate_in_key_order_and_maps_keep_the_last_value() {
    let source = SourceFile::new(
        "
        import std.array
        import std.collections.{ TreeMap, TreeSet }
        let m = [(2, 0), (1, 10), (2, 42)].iter()..collect(TreeMap).;
        let (1, 10) = m.first()..unwrap().;
        let (2, answer) = m.last()..unwrap().;
        let [1, 2] = m.keys()..collect(array.Array).;
        let [10, 42] = m.values()..collect(array.Array).;
        let s = TreeSet.from_iter([3, 2, 2].iter().)..insert(1).;
        let [1, 2, 3] = s.to_array().;
        let (1, 3) = (s.first()..unwrap()., s.last()..unwrap().);
        answer
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn ordered_keys_compare_by_type_then_by_contents() {
    let source = SourceFile::new(
        "
        import std.collections.TreeSet
        let keys = [[1, 2], [1], [], (1, 2), 1u, 2, 0.5, -2.0, -1.0].iter()..collect(TreeSet).;
        let [2, 1u, -2.0, -1.0, 0.5, (1, 2), [], [1], [1, 2]] = keys.to_array().;
        42
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn heap_and_deque_pop_return_item_and_remainder() {
    let source = SourceFile::new(
        "
        import std.collections.{ Heap, Deque }
        import std.opt.{ Option, None }
        let heap = [2, 42, 1, 42].iter()..collect(Heap)..push(42).;
        let (answer, rest) = heap.pop()..unwrap().;
        let (42, shorter) = rest.pop()..unwrap().;
        let [42, 2, 1] = shorter.to_array().;
        let [42, 42, 42, 2, 1] = heap.to_array().;
        let [1, 2, 42, 42, 42] = heap.to_sorted_array().;
        let (42, 5u) = (heap.peek()..unwrap()., heap.len().);
        let q = Deque().push_front(unit)..push_back(heap).;
        let (unit, tail) = q.pop_front()..unwrap().;
        let (Heap(), empty) = tail.pop_back()..unwrap().;
        let (unit, Heap()) = (q.front()..unwrap()., q.get(1u)..unwrap().);
        let (Option(None()), Option(None()), Option(None())) =
            (Heap().pop()., empty.pop_front()., q.get(-1).);
        answer
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn deque_rebalances_in_both_directions_without_changing_earlier_versions() {
    let source = SourceFile::new(
        "
        import std.collections.Deque
        let original = [1, 2, 3, 4, 5].iter()..collect(Deque).;
        let (1, split) = original.pop_front()..unwrap().;
        let (5, left) = split.pop_back()..unwrap().;
        let (4, front) = left.pop_back()..unwrap().;
        let (3, single) = front.pop_back()..unwrap().;
        let [2] = single.to_array().;
        let [2, 3, 4, 5] = split.to_array().;
        let (2, 4) = (split.get(0)..unwrap()., split.get(2)..unwrap().);
        let [1, 2, 3, 4, 5] = original.to_array().;
        42
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn invalid_keys_and_map_entries_report_diagnostics() {
    let source = SourceFile::new("import std.collections.Set\nSet().insert([fn(x) x]).");
    assert_failure(&source.run(), "Expected a collection key");
    let source = SourceFile::new("import std.collections.Map\n[1].iter()..collect(Map).");
    assert_failure(&source.run(), "Expected a (key, value) pair");
}
