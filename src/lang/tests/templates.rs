use super::*;

#[test]
fn guard_uses_definition_scope_and_holes_in_both_directions() {
    let defs = "let n = 100; let limit = 40;
                let Above = #(n) (0, n) if { n > limit };
                let limit = 50;";
    assert_returned(&format!("{defs} let Above(result) = Above(42); result"), 42);
    assert_returned(
        &format!("{defs} case (0, 40) {{ Above(..) => 0, _ => 42 }}"),
        42,
    );
    let source = format!("{defs} Above(40)");
    let error = assert_error(&source, "Template guard was false");
    assert_eq!(&source[error.primary_span.into_range()], "n > limit");
}

#[test]
fn guard_errors_require_a_structural_match() {
    let defs = "let T = #(x) (0, x) if { missing };";
    assert_returned(
        &format!("{defs} case (1, 42) {{ T(x) => 0, (_, x) => x }}"),
        42,
    );
    assert_error(
        &format!("{defs} case (0, 42) {{ T(..) => 0, _ => 42 }}"),
        "Variable `missing` not found",
    );
    for expr in ["T(42)", "case 42 { T(..) => 1, _ => 0 }"] {
        assert_error(
            &format!("let T = #(x) x if {{ x }}; {expr}"),
            "Expected a boolean guard, but got 42",
        );
    }
}

#[test]
fn guard_uses_hole_fixities_even_on_match_only_templates() {
    assert_returned(
        "let T = #(sub, n) (_, opr 30 sub, n) if { n sub 3 sub 2 == 9 };
         case (unit, -, 10) { T(..) => 42, _ => 0 }",
        42,
    );
}

#[test]
fn unbraced_guards_stop_at_enclosing_delimiters() {
    assert_returned("let T = #(x) x if x > 0; T(42)", 42);
    assert_returned("let { T = #(x) x if x > 0; f = fn() T(42) } f().", 42);
    assert_returned("let { T = #(x) x if x > 0 } T(42)", 42);
    assert_returned("let (T, n) = (#(x) x if x == 42, 42); T(n)", 42);
    assert_returned("let T = #(x) x; if { true } { T(42) } else { 0 }", 42);
    assert_returned("let T = #(x) x if x > 0; if true { T(42) } else { 0 }", 42);
    assert_returned("let T = #(x) x if x > 0; case 0 { T(_) => 1, _ => 42 }", 42);
    assert_error("let T = #(x) x if x > 0; T(0)", "Template guard was false");
}

#[test]
fn only_shorthand_templates_can_be_called_without_grouping() {
    assert_returned("(#(x) x)(42)", 42);
    assert_returned("(#(x) x if x > 0)(42)", 42);
    assert_returned("#{Int()}(42)", 42);
    assert_returned("#{Int()} if { true }(42)", 42);
    assert_returned(
        "let is_positive = fn(x) { x > 0 };
         (#(x) x if is_positive(x).)(42)",
        42,
    );
}

#[test]
fn template_call_preserves_nesting_and_constructor_identity() {
    assert_returned(
        "let B = fn(a, b, c) unit;
         let C = fn(a) unit;
         let D = fn(a) unit;
         let A = #(x, y) B(C(x), D(y), 3);
         let B(C(x), D(y), 3) = A(40, 2);
         x + y",
        42,
    );
}

#[test]
fn template_prefix_distinguishes_nested_templates_from_template_arguments() {
    let defs = "let Outer = fn(value) unit; let Inner = fn(x) unit;";
    assert_returned(
        &format!("{defs} let Outer(Inner(x)) = (#(x) Outer(Inner(x)))(42); x"),
        42,
    );
    assert_returned(
        &format!("{defs} let Outer(make) = Outer(#(x) Inner(x)); make(42).x"),
        42,
    );
}

#[test]
fn templates_can_be_returned_and_stored_in_tuples() {
    assert_returned(
        "let make = fn(flag) { if flag { #(x) (20, x) } else { #(x) (x, 20) } };
         let (left, right) = (make(true)., #(x) Int() as x);
         let (x, y) = left(right(22));
         x + y",
        42,
    );
}

#[test]
fn template_pattern_extracts_only_holes_and_checks_fixed_parts() {
    let defs = "let B = fn(a, b, c) unit; let C = fn(a) unit;
                let D = fn(a) unit; let E = fn(a) unit;
                let A = #(x, y) B(C(x), D(y), 3);";
    for (value, expected) in [
        ("B(C(E(42)), D(2), 3)", 42),
        ("B(C(E(42)), E(2), 3)", 0),
        ("B(C(E(42)), D(2), 4)", 0),
    ] {
        assert_returned(
            &format!("{defs} case {value} {{ A(E(..) as x, 2) => x.a, _ => 0 }}"),
            expected,
        );
    }
}

#[test]
fn constrained_identity_and_composed_templates_capture_their_definition_scope() {
    assert_returned(
        "let B = fn(x) unit;
         let OnlyB = #(x) B(x);
         let Wrapped = #(x) (OnlyB(x), 1);
         let original = B(42);
         let B = fn(x) unit;
         let Wrapped(x) = (original, 1);
         case original { B(..) => 0, OnlyB(y) => x }",
        42,
    );
    assert_error("let A = #(x) Int() as x; A(true)", "did not match");
    assert_error("let A = #(x) Int() as x; A(1, 2)", "Expected 1 arguments");
}

#[test]
fn template_patterns_expose_only_positional_holes() {
    assert_returned(
        "let S = fn(a, b) unit; let T = #(x) S(42, Int() as x);
         let T(..) = S(42, 2);
         case S(42, 2) { T(x, y) => 0, T(..) {a, ..} => 0, T(2 as x) => x }",
        2,
    );
    assert_returned(
        "let B = fn(x) unit; let A = #() B(42); let A() = A(); A().x",
        42,
    );
}

#[test]
fn alternatives_expose_holes_from_the_matching_branch() {
    assert_returned(
        "let A = #(x) ((0, x) | (x, 1));
         let A(x) = (42, 1); x",
        42,
    );
    assert!(parse_expr("#(x) ((0, x) | (y, 1))").is_err());
    assert_error(
        "let A = #(x) ((0, x) | (x, 1)); A(1)",
        "match-only template",
    );
}

#[test]
fn constructor_union_templates_extract_or_check_but_do_not_choose_a_constructor() {
    let defs = "let A = fn(x) unit; let B = fn(x) unit; let T = #(x) A(x) + B(x);";
    assert_returned(&format!("{defs} let T(x) = B(42); x"), 42);
    assert_error(&format!("{defs} T(42)"), "match-only template");
    assert_returned("let Scalar = #{Int() + Bool()}; Scalar(42)", 42);
    assert_error("#{Int() + Bool()}('x')", "did not match");
}

#[test]
fn tag_patterns_compare_union_variants_by_resolved_constructor() {
    assert_returned(
        "let Cell = fn(x, y) unit; let Alias = Cell; let Integer = Int;
         let A = #(x) (Int() as x) + Cell(x, 1);
         let B = #(y) Alias(y, 1) + (Integer() as y);
         let DifferentPayload = #(p) Alias(p, 2) + (Int() as p);
         let Ordered = #(q) Alias(q, 1) | (Int() as q);
         let Cell = fn(x, y) unit;
         let Shadowed = #(r) Cell(r, 1) + (Int() as r);
         case A { #DifferentPayload | #Ordered | #Shadowed => 0, #B => 42, _ => 0 }",
        42,
    );
    assert_returned(
        "let A = #{Int() + (Bool() + Char())};
         let B = #{(Bool() + Char()) + Int()};
         case B { #A => 42, _ => 0 }",
        42,
    );
    assert_returned(
        "let A = #{Int() | Bool()}; let B = #{Bool() | Int()};
         case B { #A => 0, _ => 42 }",
        42,
    );
    assert_error(
        "let Alias = Int; let A = #{Int() + Bool()}; let B = #{Int() + Alias()};
         case B { #A => 0, _ => 42 }",
        "Duplicate constructor `Alias`",
    );
}

#[test]
fn named_patterns_and_rest_do_not_expose_holes_or_compare_values() {
    assert_returned(
        "let tag = 20; let Tagged = #(x) (_, .., x);
         let Tagged(x) = (false, 0, 22); tag + x",
        42,
    );
    assert_error("let Tagged = #(x) (_, x); Tagged(0)", "match-only template");
    assert_error("let A = #(x) (.., x); A(0)", "match-only template");
}

#[test]
fn template_patterns_in_function_signatures() {
    assert_returned(
        "let Box = fn(x) unit; let A = #(x) Box(x);
         let use = fn(A(x)) x;
         case use { fn(A(_)) => use(Box(42))., _ => 0 }",
        42,
    );
}

#[test]
fn holes_follow_parameter_order_in_both_directions() {
    assert_returned(
        "let T = #(x, y) (y, x); let (a, 2) = T(2, 40); let T(c, 2) = (2, 40); a + c",
        80,
    );
}

#[test]
fn template_parameters_are_identifiers_used_exactly_once() {
    for source in [
        "#(x, x) x",
        "#(x) (x, x)",
        "#(x, y) x",
        "#(x) y",
        "#((x, y)) (x, y)",
        "#(_) _",
        "# _",
    ] {
        assert!(parse_expr(source).is_err(), "{source}");
    }
}

#[test]
fn constrained_holes_preserve_the_whole_argument() {
    assert_returned(
        "let T = #(x) (0, ((1, _, ..) | (2, ..)) as x);
         let T((1, a, b)) = T((1, 40, 2));
         a + b",
        42,
    );
    assert_error("let T = #(x) (1, ..) as x; T((2, 3))", "did not match");
    assert_error(
        "let T = #(x, y) (y, ..) as x; T((1, 2), 1)",
        "match-only template",
    );
}

#[test]
fn checked_template_preserves_and_matches_the_whole_argument() {
    assert_returned(
        "let { T = #{(1, ..) | (2, ..)} }
         case T((2, 42)) { T((2, n)) => n, _ => 0 }",
        42,
    );
    assert_returned("let T = #{Int()}; case true { T(_) => 0, _ => 42 }", 42);
    assert_error("#{Int()}(true)", "Pattern Int() did not match value true");
    assert_error("#{Int()}(1, 2)", "Expected 1 arguments");
}

#[test]
fn checked_template_tag_matches_the_explicit_form() {
    assert_returned(
        "let Explicit = #(value) Int() as value;
         case #{Int()} { #Explicit as tag => tag(42), _ => 0 }",
        42,
    );
}

#[test]
fn explicit_inline_tags_compare_hole_positions_without_binding_them() {
    assert_returned(
        "let T = #(x, y) (x, y);
         let a = 40;
         case T {
             #(b, a) (a, b) => 0,
             #(a, b) (a, b) => a + 2,
             _ => 0
         }",
        42,
    );
    assert_returned(
        "case (#() 42, #{Int()}) {
              (#() 42, #(n) Int() as n) if true => 42,
              _ => 0
          }",
        42,
    );
    assert_returned(
        "case #{Int()} {
             (#(n) Int() as n) as tag => tag(42),
             _ => 0
         }",
        42,
    );
}

#[test]
fn explicit_inline_tags_validate_holes_like_template_expressions() {
    for (tag, message) in [
        ("#(x, x) x", "Duplicate template parameter `x`"),
        ("#(x) (x, x)", "Undeclared or repeated template hole `x`"),
        ("#() x", "Undeclared or repeated template hole `x`"),
        ("#(x) 42", "Unused template parameter `x`"),
    ] {
        let errors = parse_expr(&format!("fn({tag}) unit")).unwrap_err();
        assert!(
            errors.iter().any(|error| error.contains(message)),
            "{errors:?}"
        );
    }
}

#[test]
fn inline_tag_patterns_check_each_stored_pair_tag() {
    let defs = "let Pair = fn(T, T(..) as left, T(..) as right) unit;";
    let outer_tag = "#{Pair(#{Int()}, ..)}";
    let ints = "Pair(#{Int()}, 1, 2)";
    eval(&format!(
        "{defs} Pair({outer_tag}, {ints}, Pair(#{{Int()}}, 3, 4))"
    ))
    .unwrap();

    for tag in ["#{Int() | Bool()}", "#{1 | 2}"] {
        let other = format!("Pair({tag}, 1, 2)");
        for (left, right, param) in [(&other[..], ints, "left"), (ints, &other, "right")] {
            assert_error(
                &format!("{defs} Pair({outer_tag}, {left}, {right})"),
                &format!("Pattern T(..) as {param} did not match"),
            );
        }
    }
}

#[test]
fn inline_tag_patterns_resolve_constructors_in_their_own_scope() {
    assert_returned(
        "let Item = fn() unit;
         let Stored = #(x) Item() as x;
         let Alias = Item;
         let Item = fn() unit;
         case Stored { #{Item()} => 0, #{Alias()} => 42 }",
        42,
    );
    assert_returned(
        "case (42, #{Int()} if { true }) { (#{Int()}, _) | (_, #{Int()}) => 0, _ => 42 }",
        42,
    );
    assert!(parse_expr("fn(#{x}) unit").is_err());
}

#[test]
fn inline_and_named_tags_compare_in_templates_and_signatures() {
    assert_returned(
        "let T = #{Int()};
         let Named = #{(#T,)};
         let Inline = #{(#{Int()},)};
         let f = fn(#{Int()}) unit;
         let g = fn(#T) unit;
         case (Inline, Named, f, g) { (#Named, #Inline, fn(#T), fn(#{Int()})) => 42 }",
        42,
    );
    assert_returned(
        "let { A = #{(#A,)}; B = #{(#{(#B,)},)} }
         case A { #B => 42, _ => 0 }",
        42,
    );
}

#[test]
fn composed_inline_tags_respect_unbound_guard_locals() {
    assert_returned(
        "let T = #{Int()};
         let A = #() unit if { let Int = Bool; case T { #{Int()} => true, _ => false } };
         let B = #() unit if { let Int = Bool; case T { #T => true, _ => false } };
         case A { #B => 0, _ => 42 }",
        42,
    );
}

#[test]
fn checked_template_guard_uses_the_defining_scope() {
    assert_returned("let hole = true; let T = #{Int()} if { hole }; T(42)", 42);
    assert_error("#{Int()} if { false } (42)", "guard");
}

#[test]
fn generic_box_uses_the_earlier_parameter_as_its_tag() {
    let defs = "let Box = fn(T, T(..) as value) unit;
                let unbox_as = fn(T, Box(#T, value)) value;
                let T = #(x) Int() as x;
                let I = #(y) Int() as y;
                let B = #(z) Bool() as z;
                let boxed = Box(I, 42);";
    assert_returned(&format!("{defs} unbox_as(T, boxed)."), 42);
    assert_error(&format!("{defs} unbox_as(B, boxed)."), "did not match");
    assert_returned(
        &format!("{defs} case I {{ fn T => 0, #B | #T as tag => unbox_as(tag, boxed). }}"),
        42,
    );
    assert!(parse_expr("case I { #T | (#B as tag) => tag }").is_err());
    assert_error(
        &format!("{defs} let Tagged = #(x) (#T, x); Tagged(42)"),
        "match-only template",
    );
    assert_returned(
        &format!("{defs} let Pass = #(tag) #T as tag; case Pass(I) {{ fn I => 42 }}"),
        42,
    );
}

#[test]
fn tag_patterns_compare_positions_and_resolve_captured_constructors() {
    let defs = "let C = fn(a,b) unit; let Alias = C;
                let A = #(x,y) C(x,y);
                let B = #(p,q) Alias(p,q);
                let Swap = #(q,p) Alias(p,q);
                let C = fn(a,b) unit;
                let Shadow = #(x,y) C(x,y);";
    assert_returned(
        &format!("{defs} case (A,A,A) {{ (#Swap, ..) | (#Shadow, ..) => 0, (#B,..) => 42 }}"),
        42,
    );
}

#[test]
fn guard_comparison_respects_captures_and_shadowing_without_running_code() {
    let defs = "let n = 2; let alias = n;
                let A = #(x) x if { let y = 1 / 0; x + y == n };
                let B = #(y) y if { let y = 1 / 0; y + y == alias };
                let C = #(z) z if { let y = 1 / 0; z + y == alias };
                let n = 3;
                let D = #(x) x if { let y = 1 / 0; x + y == n };";
    assert_returned(&format!("{defs} case A {{ #B | #D => 0, #C => 42 }}"), 42);
    assert_error(
        "let A = #(x) x if { missing }; case A { #A => 1 }",
        "Variable `missing` not found",
    );
    assert_returned(
        "let make = fn(n) fn() n; let f = make(1).; let g = f;
                     let A = #() unit if { f(). }; let B = #() unit if { g(). };
                     let f = make(2).; let C = #() unit if { f(). };
                     case A { #C => 0, #B => 42 }",
        42,
    );
}

#[test]
fn tag_lookup_uses_the_same_fields_as_other_named_patterns() {
    let defs = "let T = #(x) x; let Ns = fn(Tag) { let Alias = T; unit }; let ns = Ns(T);";
    assert_returned(&format!("{defs} case T {{ #ns.Tag => 42 }}"), 42);
    assert_returned(&format!("{defs} case T {{ #ns.Alias => 42 }}"), 42);
    assert_returned(
        &format!("{defs} case T {{ #ns.Missing => 0, #Missing => 0, _ => 42 }}"),
        42,
    );
    assert_returned(
        &format!("{defs} let f = fn(#ns.Alias) unit; case f {{ fn(#ns.Tag) => 42, _ => 0 }}"),
        42,
    );
}

#[test]
fn tag_comparison_uses_ordinary_field_lookup() {
    let defs = "let T = #(x) x; let Ns = fn(Tag) { let Alias = Tag; missing }; let ns = Ns(T);";
    let check = "let B = #() #T; case A { #B => 42 }";
    assert_returned(&format!("{defs} let A = #() #ns.Tag; {check}"), 42);
    assert_returned(&format!("{defs} let A = #() #ns.Alias; {check}"), 42);
    assert_error(
        &format!("{defs} let A = #() #ns.Other; {check}"),
        "Variable `ns.Other` not found",
    );
    assert_error(
        &format!(
            "let T = #(x) x; let Ns = fn(Tag) {{ let Tag = missing; unit }};
                  let ns = Ns(T); let A = #() #ns.Tag; {check}"
        ),
        "Variable `missing` not found",
    );
}

#[test]
fn signatures_and_composed_tags_compare_templates_recursively() {
    let defs = "let A = #(x) Int() as x; let B = #(y) Int() as y;
                let U = #(p) (#A, A(p)); let V = #(q) (#B, B(q));
                let concrete = fn(#U) 42; let generic = fn(U, #U) 0;";
    assert_returned(
        &format!(
            "{defs} case generic {{ fn(_, #V) => 0, _ => case concrete {{ fn(#V) => concrete(V). }} }}"
        ),
        42,
    );
}

#[test]
fn guards_compare_stored_struct_arguments_without_forcing_the_body() {
    let defs = "let Box = fn(x) { let field = 1 / 0; unit };
                let a = Box((1, 42)); let b = Box((1, 42)); let c = Box((2, 42));
                let A = #() unit if { a. }; let B = #() unit if { b. }; let C = #() unit if { c. };";
    assert_returned(&format!("{defs} case A {{ #C => 0, #B => 42 }}"), 42);
}
