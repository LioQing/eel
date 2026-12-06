use super::*;

#[test]
fn guard_uses_definition_scope_and_holes_in_both_directions() {
    let defs = "let n = 100 let limit = 40
                let Above = @(n) (0, n) if { n > limit }
                let limit = 50";
    assert_returned(&format!("{defs} let Above(result) = Above(42) result"), 42);
    assert_returned(
        &format!("{defs} case (0, 40) {{ Above(..) => 0 _ => 42 }}"),
        42,
    );
    let source = format!("{defs} Above(40)");
    let error = assert_error(&source, "Template guard was false");
    assert_eq!(&source[error.primary_span.into_range()], "n > limit");
}

#[test]
fn guard_errors_require_a_structural_match() {
    let defs = "let T = @(x) (0, x) if { missing }";
    assert_returned(
        &format!("{defs} case (1, 42) {{ T(x) => 0 (_, x) => x }}"),
        42,
    );
    assert_error(
        &format!("{defs} case (0, 42) {{ T(..) => 0 _ => 42 }}"),
        "Variable `missing` not found",
    );
    for expr in ["T(42)", "case 42 { T(..) => 1 _ => 0 }"] {
        assert_error(
            &format!("let T = @(x) x if {{ x }} {expr}"),
            "Expected a boolean guard, but got 42",
        );
    }
}

#[test]
fn guard_uses_hole_fixities_even_on_match_only_templates() {
    assert_returned(
        "let T = @(sub, n) (_, opr 30 sub, n) if { n sub 3 sub 2 == 9 }
         case (unit, -, 10) { T(..) => 42 _ => 0 }",
        42,
    );
}

#[test]
fn guard_requires_braces_and_leaves_a_following_conditional_alone() {
    assert!(parse_expr("@(x) x if x > 0").is_err());
    assert_returned("let T = @(x) x if { true } { T(42) } else { 0 }", 42);
}

#[test]
fn template_call_preserves_nesting_and_constructor_identity() {
    assert_returned(
        "let B = fn(a, b, c) unit
         let C = fn(a) unit
         let D = fn(a) unit
         let A = @(x, y) B(C(x), D(y), 3)
         let B(C(x), D(y), 3) = A(40, 2)
         x + y",
        42,
    );
}

#[test]
fn template_prefix_distinguishes_nested_templates_from_template_arguments() {
    let defs = "let Outer = fn(value) unit let Inner = fn(x) unit";
    assert_returned(
        &format!("{defs} let Outer(Inner(x)) = @(x) Outer(Inner(x))(42) x"),
        42,
    );
    assert_returned(
        &format!("{defs} let Outer(make) = Outer(@(x) Inner(x)) make(42).x"),
        42,
    );
}

#[test]
fn templates_can_be_returned_and_stored_in_tuples() {
    assert_returned(
        "let make = fn(flag) { if flag { @(x) (20, x) } else { @(x) (x, 20) } }
         let (left, right) = (make(true)., @(x) x @ Int())
         let (x, y) = left(right(22))
         x + y",
        42,
    );
}

#[test]
fn template_pattern_extracts_only_holes_and_checks_fixed_parts() {
    let defs = "let B = fn(a, b, c) unit let C = fn(a) unit
                let D = fn(a) unit let E = fn(a) unit
                let A = @(x, y) B(C(x), D(y), 3)";
    for (value, expected) in [
        ("B(C(E(42)), D(2), 3)", 42),
        ("B(C(E(42)), E(2), 3)", 0),
        ("B(C(E(42)), D(2), 4)", 0),
    ] {
        assert_returned(
            &format!("{defs} case {value} {{ A(x @ E(..), 2) => x.a _ => 0 }}"),
            expected,
        );
    }
}

#[test]
fn constrained_identity_and_composed_templates_capture_their_definition_scope() {
    assert_returned(
        "let B = fn(x) unit
         let OnlyB = @(x) B(x)
         let Wrapped = @(x) (OnlyB(x), 1)
         let original = B(42)
         let B = fn(x) unit
         let Wrapped(x) = (original, 1)
         case original { B(..) => 0 OnlyB(y) => x }",
        42,
    );
    assert_error("let A = @(x) x @ Int() A(true)", "did not match");
    assert_error("let A = @(x) x @ Int() A(1, 2)", "Expected 1 arguments");
}

#[test]
fn template_patterns_expose_only_positional_holes() {
    assert_returned(
        "let S = fn(a, b) unit let T = @(x) S(42, x @ Int())
         let T(..) = S(42, 2)
         case S(42, 2) { T(x, y) => 0 T(..) {a, ..} => 0 T(x @ 2) => x }",
        2,
    );
    assert_returned(
        "let B = fn(x) unit let A = @() B(42) let A() = A() A().x",
        42,
    );
}

#[test]
fn alternatives_expose_holes_from_the_matching_branch() {
    assert_returned(
        "let A = @(x) ((0, x) | (x, 1))
         let A(x) = (42, 1) x",
        42,
    );
    assert!(parse_expr("@(x) ((0, x) | (y, 1))").is_err());
    assert_error("let A = @(x) ((0, x) | (x, 1)) A(1)", "match-only template");
}

#[test]
fn named_patterns_and_rest_do_not_expose_holes_or_compare_values() {
    assert_returned(
        "let tag = 20 let Tagged = @(x) (_, .., x)
         let Tagged(x) = (false, 0, 22) tag + x",
        42,
    );
    assert_error("let Tagged = @(x) (_, x) Tagged(0)", "match-only template");
    assert_error("let A = @(x) (.., x) A(0)", "match-only template");
}

#[test]
fn template_patterns_in_function_signatures() {
    assert_returned(
        "let Box = fn(x) unit let A = @(x) Box(x)
         let use = fn(A(x)) x
         case use { fn(A(_)) => use(Box(42)). _ => 0 }",
        42,
    );
}

#[test]
fn holes_follow_parameter_order_in_both_directions() {
    assert_returned(
        "let T = @(x, y) (y, x) let (a, 2) = T(2, 40) let T(c, 2) = (2, 40) a + c",
        80,
    );
}

#[test]
fn template_parameters_are_identifiers_used_exactly_once() {
    for source in [
        "@(x, x) x",
        "@(x) (x, x)",
        "@(x, y) x",
        "@(x) y",
        "@((x, y)) (x, y)",
        "@(_) _",
        "@ _",
    ] {
        assert!(parse_expr(source).is_err(), "{source}");
    }
}

#[test]
fn constrained_holes_preserve_the_whole_argument() {
    assert_returned(
        "let T = @(x) (0, x @ ((1, _, ..) | (2, ..)))
         let T((1, a, b)) = T((1, 40, 2))
         a + b",
        42,
    );
    assert_error("let T = @(x) x @ (1, ..) T((2, 3))", "did not match");
    assert_error(
        "let T = @(x, y) x @ (y, ..) T((1, 2), 1)",
        "match-only template",
    );
}
