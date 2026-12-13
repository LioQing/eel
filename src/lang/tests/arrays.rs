use super::*;

#[test]
fn literals_are_ordered_and_keep_elements_unforced() {
    assert_error(
        "[missing_first, missing_second]",
        "Variable `missing_first` not found",
    );
    assert_returned(
        "let Delayed = fn(x) missing;
         let [[], [Delayed(x), true, 42,],] = [[], [Delayed(42), true, 6 * 7]];
         x",
        42,
    );
}

#[test]
fn patterns_match_only_arrays_with_the_required_elements() {
    assert_returned(
        "case ([1, 2], unit, (1, 2), [1], []) {
             ([1], _, _, _, _) => 0,
             (_, [..], _, _, _) => 0,
             (_, _, [..], _, _) => 0,
             (_, _, _, [_, .., _], _) => 0,
             ([.., 2], _, _, [1, ..], []) => 42
         }",
        42,
    );
}

#[test]
fn named_rest_handles_empty_and_full_slices() {
    assert_returned(
        "let [.. as whole] = [20, 22];
         let [first, .. as gap, last] = whole;
         case gap {
             [] => { first + last }
             _ => 0
         }",
        42,
    );
}

#[test]
fn arrays_work_in_templates_and_signature_patterns() {
    assert_returned(
        "let Build = #(n) [n, 1];
         let Head = #(n) [n, ..];
         let OtherHead = #(m) [m, ..];
         let read = fn(Head(n)) n;
         let take = fn([1, ..]) unit;
         case (OtherHead, take, Build(42)) {
             (#Head, fn([1, ..]), items) => read(items).,
             _ => 0
         }",
        42,
    );
}

#[test]
fn template_with_named_rest_is_match_only() {
    assert_error(
        "let Rest = #(tail) [0, .. as tail];
         Rest([42])",
        "Cannot construct a value with a match-only template",
    );
}
