use super::*;

#[test]
fn test_tuple_elements_evaluate_left_to_right() {
    assert_error(
        "(missing_first, missing_second)",
        "Variable `missing_first` not found",
    );
}

#[test]
fn test_tuple_keeps_unforced_structs() {
    assert_returned(
        "let delayed = fn(x) missing;
         case (delayed(42),) { (delayed(x),) => x; _ => 0 }",
        42,
    );
}

#[test]
fn test_tuple_pattern_wrong_arity_does_not_leak_bindings() {
    assert_returned(
        "let tag = 42;
         case (7, (1, 2)) { (tag, (_,)) => 0; _ => tag }",
        42,
    );
}

#[test]
fn test_tuple_pattern_does_not_match_same_arity_struct() {
    assert_returned(
        "let Pair = fn(x, y) unit;
         case Pair(1, 2) { (_, _) => 0; Pair(a, b) => { a + b } }",
        3,
    );
}

#[test]
fn test_tuple_element_fixity_and_nested_pattern_shadowing() {
    assert_returned(
        "let opl 85 sub = -;
         case (10 sub 3 * 2, (sub,)) {
             (14, (sub,)) => { 10 sub 3 * 2 }
             _ => 0
         }",
        4,
    );
}

#[test]
fn test_unit_expression_and_pattern() {
    assert_eq!(eval("()").unwrap(), Value::Prim(Prim::Unit));
    assert_returned("case unit { () => 42; _ => 0 }", 42);
}

#[test]
fn tuples_display_nested_elements_but_cannot_be_forced() {
    let value = eval("((), (1,), 6 * 7, (2.5, 3,))").unwrap();
    assert_eq!(value.to_string(), "(unit, (1,), 42, (2.5, 3))");
    assert_error("(1, 2).", "Expected a struct");
}
