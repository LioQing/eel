mod common;

use common::{SourceFile, assert_failure, assert_returned};

#[test]
fn member_patterns_use_visible_fields_and_compose_with_arguments() {
    assert_returned(
        "let captured = 50
         let A = fn(x) { let x = 40 let pair = (2, 3) missing }
         let read = fn(A(1) { pair = (y, _), x, }) { x + y }
         case A(1) {
             _ { captured, .. } => 0
             A { x } => 0
             A(2) { .. } => 0
             _(..) { x = 40, .. } => read(A(1)).
         }",
        42,
    );
    assert_returned("let A = fn() missing let A {} = A() 42", 42);
}

#[test]
fn member_rest_is_final_and_fields_are_unique() {
    for fields in ["x, x = _", ".., x", "x ..", ".., .."] {
        let source = format!("case 0 {{ _ {{ {fields} }} => 0 }}");
        assert_failure(&SourceFile::new(source).run(), "Parsing failed");
    }
}

#[test]
fn colons_remain_valid_in_member_names() {
    assert_returned(
        "let A = fn() { let : = 40 let x:y = 2 missing }
         let A { :, x:y = z } = A()
         : + z",
        42,
    );
}

#[test]
fn test_primitive_type_patterns_match_exact_types_and_bind_values() {
    let cases = [
        ("unit", "()"),
        ("float", "42.0"),
        ("int", "42"),
        ("uint", "42u"),
        ("char", "'🦀'"),
        ("bool", "false"),
    ];
    for (ty, value) in cases {
        let mut source = format!("case ({value}) {{\n");
        for (other, _) in cases {
            if other != ty {
                source.push_str(&format!("is({other}) => 0\n"));
            }
        }
        source.push_str(&format!(
            "x @ is({ty}) => {{ case x {{ {value} => 42 _ => 0 }} }}\n_ => 0 }}"
        ));
        assert_returned(&source, 42);
    }
}

#[test]
fn test_primitive_type_patterns_do_not_match_non_primitives() {
    for value in ["(42,)", "Box", "Box(42)"] {
        let source = format!(
            "let Box = fn(value) missing
             case ({value}) {{
                 is(unit) or is(float) or is(int) or is(uint) or is(char) or is(bool) => 0
                 _ => 42
             }}"
        );
        assert_returned(&source, 42);
    }
}

#[test]
fn test_primitive_type_patterns_in_let_parameters_and_signatures() {
    assert_returned(
        "let f = fn(x @ (is(int) or is(uint))) x
         let g = fn(x @ is(int)) x
         case g {
             fn(is(uint)) => 0
             fn(is(int)) => {
                 let x @ is(int) = f(g(42).).
                 x
             }
             _ => 0
         }",
        42,
    );
    let output = SourceFile::new("let x @ is(int) = 42u missing").run();
    assert_failure(&output, "Pattern x @ is(int) did not match value 42u");
}

#[test]
fn test_primitive_type_patterns_require_one_supported_type() {
    for patt in ["is()", "is(string)", "is(chart)", "is(_)", "is(int, uint)"] {
        let source = format!("case 42 {{ x @ {patt} => 0 _ => 42 }}");
        assert_failure(&SourceFile::new(source).run(), "Parsing failed");
    }
}

#[test]
fn test_primitive_type_names_and_bare_is_are_still_identifiers() {
    assert_returned("let int = 42 let is = fn(x) x is(int).", 42);
}

#[test]
fn test_signature_patterns() {
    assert_returned(
        "let M = fn(x) x let alias = M
         let M = fn(x) missing
         case alias { fn M => 0 fn(_, _) => 0 m @ fn alias => m(42). }",
        42,
    );
    assert_returned(
        "let List = fn(x) x let Old = List
         let f = fn(xs @ List(_)) missing let any = fn(x) missing
         let List = fn(x) x
         case (f, any) {
             (fn(List(_)), _) or (_, fn(Old(_))) => 0
             (fn(Old(_)), fn(_)) => 42
         }",
        42,
    );
}

#[test]
fn test_rest_matches_zero_or_more_fields() {
    assert_returned(
        "let S = fn(a, b, c) missing
         let (S(1, .., x), .., y) = (S(1, 2, 20), 22)
         case S { fn(_, _, _, _, ..) => 0 fn(.., _) => { x + y } }",
        42,
    );
    assert_returned("case () { (..) => 42 }", 42);
    for patt in ["..", "(.., ..)", "S(x @ ..)", "fn(.., _, ..)", "(. .,)"] {
        let source = format!("case 0 {{ _ => 42 {patt} => 0 }}");
        assert_failure(&SourceFile::new(&source).run(), "Parsing failed");
    }
}

#[test]
fn test_struct_wildcard_matches_any_struct_without_forcing() {
    assert_returned(
        "let Empty = fn() missing
         let anonymous = (fn(value) missing)(42)
         case (Empty(), anonymous) {
             (_(..), x @ _(..)) => x.value
             _ => 0
         }",
        42,
    );
}

#[test]
fn test_struct_wildcard_does_not_match_other_values() {
    for value in ["42", "unit", "(42,)", "fn() missing"] {
        let source = format!("case ({value}) {{ x @ _(..) => 0 _ => 42 }}");
        assert_returned(&source, 42);
    }

    let output = SourceFile::new("let x @ _(..) = 42 missing").run();
    assert_failure(&output, "Pattern x @ _(..) did not match value 42");
}

#[test]
fn test_struct_wildcard_requires_exactly_a_rest_pattern() {
    for patt in [
        "_()",
        "_(_)",
        "_(arg)",
        "_(1)",
        "_(.., arg)",
        "_(..,)",
        "_(. .)",
    ] {
        let source = format!("case 0 {{ x @ {patt} => 0 _ => 42 }}");
        assert_failure(&SourceFile::new(&source).run(), "Parsing failed");
    }
}

#[test]
fn test_struct_wildcard_in_parameter_and_signature_patterns() {
    assert_returned(
        "let Box = fn(value) missing
         let named = fn(Box(_)) missing
         let any_struct = fn(x @ _(..)) x.value
         let any_value = fn(_) missing
         case (named, any_struct, any_value) {
             (_, _, fn(_(..))) => 0
             (fn(_(..)), run @ fn(_(..)), _) => run(Box(42)).
             _ => 0
         }",
        42,
    );
}

#[test]
fn test_alternatives_try_in_order_and_discard_failed_bindings() {
    assert_returned(
        "case (0, 42) { (x, 0) or (0, x) or (_, x) => x _ => 1 }",
        42,
    );
    assert_returned("case (42, 7) { (x, _) or (_, x) => x }", 42);
    assert_returned("case (1, 2) { (3, _) or (4, _) => 0 _ => 42 }", 42);
    assert_returned("case 42 { 0 or _ => 42 }", 42);
}

#[test]
fn test_alternatives_compare_bindings_by_name_not_position() {
    assert_returned(
        "case (1, 7, 49) { (0, x, y) or (1, y, x) => { x - y } }",
        42,
    );
}

#[test]
fn test_rejects_inconsistent_alternatives_even_if_unused() {
    for (source, messages) in [
        (
            "case 0 { 0 => 42 (x, _) or (_, _) => 1 }",
            &["Expected 1 names to bind to, but got 0"][..],
        ),
        (
            "let Box = fn(x) x let f = fn(Box(x or y)) x 42",
            &["Expected matching bind names: expected x, but got y"],
        ),
        (
            "let _ or a @ _ = 42 42",
            &["Expected 0 names to bind to, but got 1"],
        ),
        (
            "case (-, +, *, 0) {
                (opr 1 sub, opl 2 add, opl 3 mul, 0) or
                (opl 1 sub, opl 4 add, mul, 1) => 42
            }",
            &[
                "Expected matching bind annotations",
                "expected `opr 1 sub`, but got `opl 1 sub`",
                "expected `opl 2 add`, but got `opl 4 add`",
                "expected `opl 3 mul`, but got unannotated `mul`",
            ],
        ),
    ] {
        let output = SourceFile::new(source).run();
        assert_failure(&output, "Parsing failed");
        for message in messages {
            assert_failure(&output, message);
        }
    }
}

#[test]
fn test_alias_captures_original_struct_without_forcing() {
    assert_returned(
        "let Box = fn(item) missing
         let old = Box((1, 22))
         case old {
             whole @ Box((2 or 3, x)) => 0
             whole @ Box((0 or 1, x)) => { case whole.item { (_, y) => { x + y - 2 } } }
         }",
        42,
    );
    assert_returned("case 21 { x @ y @ (20 or 21) => { x + y } }", 42);
}

#[test]
fn test_alias_and_alternatives_work_in_parameters_let_and_fields() {
    assert_returned(
        "let f = fn(arg @ ((0, x) or (1, x))) {
             let pair @ ((0, y) or (1, y)) = arg
             let (_ignored, _) = pair
             missing
         }
         let applied = f((1, 21))
         applied.x + applied.y",
        42,
    );
    assert_returned(
        "let f = fn(arg @ _) { let pair @ (_, _) = arg missing }
         case f((0, 42)).pair { (_, _answer) => _answer }",
        42,
    );
}

#[test]
fn test_alias_and_alternatives_work_in_let_bind() {
    assert_returned(
        "let Identity = fn(value) { let bind = fn(next) next(value). unit }
         let whole @ ((0, x) or (1, x)) <- Identity((1, 21))
         case whole { (_, y) => { x + y } }",
        42,
    );
}

#[test]
fn test_alternatives_and_aliases_preserve_scoped_fixities() {
    assert_returned(
        "let apply = fn((0, opr 1 sub @ _) or (1, opr 1 sub @ _)) { 43 sub 3 sub 2 }
         apply((1, -)).",
        42,
    );
    assert_returned(
        "case (42, 1) { (opl 1 op @ 0, _) or (1, opl 1 op @ _) => 0 _ => 42 }",
        42,
    );
    let output =
        SourceFile::new("case (42, -) { (opl 1 op @ _, _) or (_, opl 1 op @ _) => 0 }").run();
    assert_failure(&output, "Expected an operator");
}

#[test]
fn test_let_destructures_against_outer_constructor_without_forcing() {
    assert_returned(
        "let Box = fn(x) { missing }
         let Alias = Box
         let (Alias, Alias((x, (), 7))) = (20, Box((22, unit, 7)))
         Alias + x",
        42,
    );
}

#[test]
fn test_let_pattern_requires_a_complete_match() {
    for source in [
        "let (x, y) = (42,) missing",
        "let (x, 0) = (42, 1) missing",
        "let Box = fn(x) x let old = Box(42) let Box = fn(x) x let Box(y) = old missing",
    ] {
        let output = SourceFile::new(source).run();
        assert_failure(&output, "did not match value");
        assert_failure(&output, "Initializer supplied here");
    }
}

#[test]
fn test_parameter_patterns_match_at_application_and_keep_positional_args() {
    let output = SourceFile::new("let f = fn((x, y)) missing let unused = f(0) 42").run();
    assert_failure(&output, "Pattern (x, y) did not match value 0");
    assert_failure(&output, "Argument passed here");
    assert_returned(
        "let f = fn((x, y), 7) missing
         let f((a, b), tag) = f((20, 15), 7)
         a + b + tag",
        42,
    );
}

#[test]
fn test_argument_evaluation_error_does_not_get_a_pattern_label() {
    let output = SourceFile::new("let f = fn((x, y)) x f(missing).").run();
    assert_failure(&output, "Variable `missing` not found");
    let stderr = std::str::from_utf8(&output.stderr).unwrap();
    assert!(!stderr.contains("Argument passed here"), "{stderr}");
}

#[test]
fn test_parameter_constructor_lookup_uses_definition_scope() {
    assert_returned(
        "let Box = fn(x) missing
         let old = Box(22)
         let f = fn(Box, Box(x)) { Box + x }
         let Box = fn(x) missing
         f(20, old).",
        42,
    );
}

#[test]
fn test_recursive_member_patterns_use_peers_and_nested_operator_fixity() {
    assert_returned(
        "let {
            apply = fn(Tag((opr 1 sub, n))) { n sub 3 sub 2 }
            Tag = fn(x) missing
         }
         apply(Tag((-, 10))).",
        9,
    );
}

#[test]
fn test_struct_pattern_rejects_too_few_args() {
    assert_returned(
        "let pair = fn(x, y) { unit } case pair(42, 7) { pair(a) => 1 _ => 0 }",
        0,
    );
}

#[test]
fn test_struct_pattern_rejects_too_many_args() {
    assert_returned(
        "let box = fn(x) { unit } case box(42) { box(a, b) => 1 _ => 0 }",
        0,
    );
}

#[test]
fn test_struct_pattern_matches_zero_args() {
    assert_returned(
        "let empty = fn() { unit } case empty() { empty() => 1 _ => 0 }",
        1,
    );
}

#[test]
fn test_struct_pattern_rejects_empty_pattern_for_nonempty_struct() {
    assert_returned(
        "let box = fn(x) { unit } case box(42) { box() => 1 _ => 0 }",
        0,
    );
}

#[test]
fn test_struct_pattern_rejects_nonempty_pattern_for_empty_struct() {
    assert_returned(
        "let empty = fn() { unit } case empty() { empty(a) => 1 _ => 0 }",
        0,
    );
}

#[test]
fn test_struct_pattern_matches_exact_arity_and_binds_args() {
    assert_returned(
        "let pair = fn(x, y) { unit } case pair(42, 7) { pair(a, b) => { a - b } _ => 0 }",
        35,
    );
}

#[test]
fn test_struct_pattern_matches_nested_args_and_binds_values() {
    assert_returned(
        "
        let box = fn(x) { unit }
        let pair = fn(x, y) { unit }
        case pair(7, box(42)) {
            pair(a, box(b)) => { a + b }
            _ => 0
        }
        ",
        49,
    );
}

#[test]
fn test_struct_pattern_nested_arity_mismatch_preserves_fallback_bindings() {
    for pattern in ["outer(tag, inner())", "outer(tag, inner(a, b))"] {
        let src = format!(
            "
            let tag = 99
            let inner = fn(x) {{ unit }}
            let outer = fn(tag, item) {{ unit }}
            case outer(7, inner(42)) {{
                {pattern} => 1
                _ => tag
            }}
            "
        );

        assert_returned(&src, 99);
    }
}

#[test]
fn test_struct_pattern_falls_through_to_matching_arm() {
    assert_returned(
        "
        let box = fn(x) { unit }
        case box(42) {
            box() => 0
            box(a, b) => 1
            box(41) => 2
            box(a) => a
            _ => 3
        }
        ",
        42,
    );
}
