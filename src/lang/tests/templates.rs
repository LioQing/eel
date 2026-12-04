use super::*;

#[test]
fn template_call_preserves_nesting_and_constructor_identity() {
    assert_returned(
        "let B = fn(a, b, c) unit
         let C = fn(a) unit
         let D = fn(a) unit
         let A = @ B(C(_), _ @ D(..), 3)
         let B(C(x), D(y), 3) = A(40, D(2))
         x + y",
        42,
    );
}

#[test]
fn template_prefix_distinguishes_nested_templates_from_template_arguments() {
    let defs = "let Outer = fn(value) unit let Inner = fn(x) unit";
    assert_returned(
        &format!("{defs} let Outer(Inner(x)) = @ Outer(Inner(_))(42) x"),
        42,
    );
    assert_returned(
        &format!("{defs} let Outer(make) = Outer(@ Inner(_)) make(42).x"),
        42,
    );
}

#[test]
fn templates_can_be_returned_and_stored_in_tuples() {
    assert_returned(
        "let make = fn(flag) { if flag { @ (20, _) } else { @ (_, 20) } }
         let (left, right) = (make(true)., @ _ @ Int())
         let (x, y) = left(right(22))
         x + y",
        42,
    );
}

#[test]
fn template_pattern_extracts_only_holes_and_checks_fixed_parts() {
    let defs = "let B = fn(a, b, c) unit let C = fn(a) unit
                let D = fn(a) unit let E = fn(a) unit
                let A = @ B(C(_), _ @ D(..), 3)";
    for (value, expected) in [
        ("B(C(E(42)), D(2), 3)", 42),
        ("B(C(E(42)), E(2), 3)", 0),
        ("B(C(E(42)), D(2), 4)", 0),
    ] {
        assert_returned(
            &format!("{defs} case {value} {{ A(x @ E(..), _(2)) => x.a _ => 0 }}"),
            expected,
        );
    }
}

#[test]
fn constrained_identity_and_composed_templates_capture_their_definition_scope() {
    assert_returned(
        "let B = fn(x) unit
         let OnlyB = @ _ @ B(..)
         let Wrapped = @ (OnlyB(_), 1)
         let original = B(42)
         let B = fn(x) unit
         let Wrapped(x) = Wrapped(original)
         case x { B(..) => 0 OnlyB(y) => y.x }",
        42,
    );
    assert_error("let A = @ _ @ Int() A(true)", "did not match");
    assert_error("let A = @ _ @ Int() A(1, 2)", "Expected 1 arguments");
}

#[test]
fn template_patterns_expose_only_positional_holes() {
    assert_returned(
        "let S = fn(a, b) unit let T = @ S(42, _ @ Int())
         let T(..) = S(42, 2)
         case S(42, 2) { T(x, y) => 0 T(..) {a, ..} => 0 T(x @ 2) => x }",
        2,
    );
    assert_returned("let B = fn(x) unit let A = @ B(42) let A() = A() A().x", 42);
}

#[test]
fn alternatives_expose_holes_from_the_matching_branch() {
    assert_returned(
        "let A = @ ((0, _) | (_, 1))
         let A(x) = (42, 1) x",
        42,
    );
    assert!(parse_expr("@ ((0, _) | (_, _))").is_err());
    assert_error("let A = @ ((0, _) | (_, 1)) A(1)", "match-only template");
}

#[test]
fn named_patterns_and_rest_do_not_expose_holes_or_compare_values() {
    assert_returned(
        "let tag = 20 let Tagged = @ (tag, .., _)
         let Tagged(x) = (false, 0, 22) tag + x",
        42,
    );
    assert_error("let Tagged = @ (tag, _) Tagged(0)", "match-only template");
    assert_error("let A = @ (.., _) A(0)", "match-only template");
}

#[test]
fn template_patterns_in_function_signatures() {
    assert_returned(
        "let Box = fn(x) unit let A = @ Box(_)
         let use = fn(A(x)) x
         case use { fn(A(_)) => use(Box(42)). _ => 0 }",
        42,
    );
}
