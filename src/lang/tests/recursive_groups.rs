use super::*;

#[test]
fn deep_non_tail_calls() {
    assert_returned(
        "let count = fn(n) { case n { 0 => 0; _ => 1 + count(n - 1). } }; count(10000).",
        10000,
    );
}

#[test]
fn deep_mutual_tail_calls() {
    assert_returned(
        "let {
             even = fn(n) { case n { 0 => 1; _ => odd(n - 1). } };
             odd = fn(n) { let next = n - 1; even(next). }
         }
         even(10000).",
        1,
    );
}

#[test]
fn test_mutual_recursion_works_in_both_declaration_orders() {
    let odd = "odd = fn(n) { case n { 0 => 0; _ => even(n - 1). } }";
    let even = "even = fn(n) { case n { 0 => 1; _ => odd(n - 1). } }";

    for (first, second) in [(odd, even), (even, odd)] {
        assert_returned(
            &format!("let {{\n    {first};\n    {second}\n}}\neven(4). + odd(5)."),
            2,
        );
    }
}

#[test]
fn test_escaped_recursive_closure_keeps_original_peers_and_struct_names() {
    assert_returned(
        "let alias = {
             let peer = fn(n) { 0 };
             let {
                 first = fn(n) { peer(n) };
                 peer = fn(n) { n }
             }
             first
         };
         let peer = fn(n) { 0 };
         let first = fn(n) { 0 };
         let value = alias(42);
         case value { alias(42) => { case value. { peer(n) => 0; original => original. } } }",
        42,
    );
}

#[test]
fn test_escaped_deferred_struct_can_call_a_peer() {
    assert_returned(
        "let value = {
             let base = 42;
             let {
                 first = fn() { second(). };
                 second = fn() { base }
             }
             first()
         };
         let base = 0;
         let second = fn() { 0 };
         value.",
        42,
    );
}

#[test]
fn test_group_parameter_shadows_peer() {
    assert_returned(
        "let {
             f = fn(peer) { peer };
             peer = fn() { 0 }
         }
         f(42).",
        42,
    );
}

#[test]
fn test_recursive_closures_use_later_operators_with_independent_fixities() {
    assert_returned(
        "let {
             first = fn() { 10 sub 3 sub 2 join 5 join 1 };
             opr 4 sub = fn(a, b) { a - b };
             opl 2 join = fn(a, b) { a * 2 + b }
         }
         first().",
        47,
    );
}

#[test]
fn test_template_and_function_can_reference_each_other_in_either_order() {
    let template = "Make = #(n) Box(n) if { accepts(n). }";
    let function = "accepts = fn(n) {
        case n { 0 => true; _ => case Box(n - 1) { Make(_) => true; _ => false } }
    }";
    for (first, second) in [(template, function), (function, template)] {
        assert_returned(
            &format!(
                "let {{ {first}; {second}; Box = fn(n) n }}
                 let Make(n) = Make(2); n + 40"
            ),
            42,
        );
    }
}

#[test]
fn test_escaped_templates_keep_peers_for_construction_and_matching() {
    assert_returned(
        "let T = {
             let { T = #(x) (1, Peer(x)); Peer = #(x) (0, x) }
             T
         };
         let Peer = #(x) (2, x);
         let T(x) = (1, (0, 40));
         let (1, (0, y)) = T(2);
         x + y",
        42,
    );
}

#[test]
fn test_recursive_template_can_match_finite_nested_values() {
    assert_returned(
        "let { Nested = #(x) ((0, x) | (1, Nested(x))) }
         let Nested(x) = (1, (1, (0, 42))); x",
        42,
    );
}

#[test]
fn test_template_tag_comparison_terminates_on_recursive_references() {
    assert_returned(
        "let { A = #() (#A, 1); B = #() (#B, 1); C = #() (#C, 2) }
         case A { #C => 0; #B => 42 }",
        42,
    );
}

#[test]
fn test_templates_use_and_provide_group_fixities() {
    assert_returned(
        "let {
             Check = #(n) n if { n sub 3 sub 2 == 9 };
             make = fn() { Check(10) join 11 * 2 };
             opr 30 sub = fn(a, b) { a - b };
             opl 90 join = #(a, b) Pair(a, b);
             Pair = fn(a, b) { a + b }
         }
         make().",
        42,
    );
}
