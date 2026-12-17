use super::*;

#[test]
fn constructor_value_paths_resolve_in_their_own_scopes() {
    assert_returned(
        "let Tag = fn() unit;
         let Inner = fn(Tag) unit;
         let Outer = fn(inner) unit;
         let ns = Outer(Inner(Tag));
         let alias = ns.inner;
         let tagged = #(x) (fn ns.inner.Tag, x);
         let f = fn(fn ns.inner.Tag) unit;
         let ns = Outer(Inner(Int));
         let pair = tagged(42);
         let tagged(x) = pair;
         case (pair, f) {
             ((fn ns.inner.Tag, _), _) => 0,
             ((fn alias.Tag, _), fn(fn alias.Tag)) => x
         }",
        42,
    );
}

#[test]
fn named_constructor_patterns_use_definition_scope_in_templates() {
    assert_returned(
        "let Point = fn(T, T(..) as x, T(..) as y) unit;
         let IntPoint = #(x, y) Point(fn Int, x, y);
         let Integer = Int;
         let Int = fn() unit;
         let p = IntPoint(1, 2);
         let Point(fn Integer, _, _) = p;
         let IntPoint(a, b) = p;
         case Point(Int, Int(), Int()) { IntPoint(_, _) => 0, _ => { a + b } }",
        3,
    );
}

#[test]
fn named_constructor_patterns_distinguish_constructors_and_instances() {
    assert_returned(
        "let A = fn() unit;
         let Alias = A;
         let f = fn(fn A) unit;
         let A = fn() unit;
         case (Alias, Alias(), f) {
             (fn A, _, _) | (_, fn Alias, _) | (_, _, fn(fn A)) => 0,
             (fn Alias, Alias(), fn(fn Alias)) => 42
         }",
        42,
    );
}

#[test]
fn member_patterns_use_visible_fields_and_compose_with_arguments() {
    assert_returned(
        "let captured = 50;
         let A = fn(x) { let x = 40; let pair = (2, 3); missing };
         let read = fn(A(1) { pair = (y, _), x, }) { x + y };
         case A(1) {
             _ { captured, .. } => 0,
             A { x } => 0,
             A(2) { .. } => 0,
             _(..) { x = 40, .. } => read(A(1)).
         }",
        42,
    );
    assert_returned("let A = fn() missing; let A {} = A(); 42", 42);
}

#[test]
fn qualified_constructor_patterns_use_visible_fields_and_definition_identity() {
    assert_returned(
        "let Tag = fn(x) missing;
         let Other = fn(x) missing;
         let Inner = fn() { let Tag = Tag; missing };
         let Outer = fn() { let inner = Inner(); let Other = Other; missing };
         let ns = Outer();
         let read = fn(ns.inner.Tag(x)) x;
         let ns_alias = ns;
         let ns = unit;
         let ns_alias.inner.Tag(answer) = Tag(42);
         case (Tag(answer), read) {
             (ns_alias.Other(_), _) => 0,
             (ns_alias.Tag(_), _) => 0,
             (ns_alias.inner.Tag(x), fn(ns_alias.inner.Tag(_))) => read(Tag(x)).
         }",
        42,
    );
}

#[test]
fn qualified_constructor_patterns_report_errors_from_field_initializers() {
    assert_error(
        "let Tag = fn() unit;
         let Broken = fn() { let Tag = missing; };
         let ns = Broken();
         case Tag() { ns.Tag() => 0, _ => 42 }",
        "Variable `missing` not found",
    );
}

#[test]
fn member_rest_is_final_and_fields_are_unique() {
    for fields in ["x, x = _", ".., x", "x ..", ".., .."] {
        let source = format!("case 0 {{ _ {{ {fields} }} => 0 }}");
        assert!(parse_expr(&source).is_err(), "{source}");
    }
}

#[test]
fn colons_remain_valid_in_member_names() {
    assert_returned(
        "let A = fn() { let : = 40; let x:y = 2; missing };
         let A { :, x:y = z } = A();
         : + z",
        42,
    );
}

#[test]
fn test_primitive_constructor_patterns_match_exact_types_and_bind_values() {
    let cases = [
        ("Unit", "()"),
        ("Float", "42.0"),
        ("Int", "42"),
        ("Uint", "42u"),
        ("Char", "'🦀'"),
        ("Bool", "false"),
    ];
    for (ty, value) in cases {
        let mut source = format!("case ({value}) {{\n");
        for (other, _) in cases {
            if other != ty {
                source.push_str(&format!("{other}() => 0,\n"));
            }
        }
        source.push_str(&format!(
            "{ty}() as x => {{ case x {{ {value} => 42, _ => 0 }} }}\n_ => 0 }}"
        ));
        assert_returned(&source, 42);
    }
}

#[test]
fn test_primitive_constructor_patterns_do_not_match_non_primitives() {
    for value in ["(42,)", "Box", "Box(42)", "Int"] {
        let source = format!(
            "let Box = fn(value) missing;
             case ({value}) {{
                 Unit() | Float() | Int() | Uint() | Char() | Bool() => 0,
                 _ => 42
             }}"
        );
        assert_returned(&source, 42);
    }
}

#[test]
fn test_primitive_constructor_patterns_in_let_parameters_and_signatures() {
    assert_returned(
        "let f = fn((Int() | Uint()) as x) x;
         let g = fn(Int() as x) x;
         let Integer = Int;
         let Int = fn() missing;
         case g {
             fn(Uint()) | fn(Int()) => 0,
             fn(Integer()) => {
                 let Integer() as x = f(g(42).).;
                 x
             }
             _ => 0
         }",
        42,
    );
    assert_error(
        "let Int() as x = 42u; missing",
        "Pattern Int() as x did not match value 42u",
    );
}

#[test]
fn test_primitive_patterns_expose_public_members_but_no_positional_fields() {
    assert_returned(
        "case 42 {
             Int(_) => 0,
             Int() {} => 0,
             Int() { value, .. } => 0,
             Int() { add } => 0,
             Int() { add, .. } => add(0).
         }",
        42,
    );
    assert_returned(
        "let _ { add, .. } = 40;
         let _(..) { to_int, .. } = 2u;
         add(to_int().).",
        42,
    );
    assert_returned(
        "let Unit() { eq, ne, cmp, lt, le, gt, ge, min, max, clamp, to_formatted_str, to_str } = unit;
         if eq(unit). { 42 } else { 0 }",
        42,
    );
    assert_error("(42).value", "has no field `value`");
}

#[test]
fn test_primitive_constructor_patterns_resolve_aliases_and_shadowing() {
    assert_returned(
        "let namespace = fn() { let Integer = Int; missing };
         let ns = namespace();
         let Int = fn() missing;
         let Int() = Int();
         case 42 {
             Int() => 0,
             ns.Integer() as x => x
         }",
        42,
    );
    assert_returned("let is = fn(int) int; case is(42) { is(x) => x }", 42);
}

#[test]
fn test_primitive_constructors_match_zero_parameter_signatures() {
    assert_returned(
        "let Integer = Int;
         case (Integer, Int, 42) {
             (fn(_), _, _) | (_, _, fn(..)) => 0,
             (fn(), fn(..), Int()) => 42,
             _ => 0
         }",
        42,
    );
}

#[test]
fn test_primitive_constructors_return_defaults_directly() {
    assert_returned("let call = fn(fn() as f) f(); call(Int).", 0);
    assert_returned(
        "case (Uint(), Float(), Bool(), 42) { (0u, 0.0, false, Int() as x) => x }",
        42,
    );
    assert_error("Int(1)", "Expected 0 arguments");
}

#[test]
fn test_signature_patterns() {
    assert_returned(
        "let f = fn(x) x;
         case f { fn(_, _) => 0, fn(_) as matched => matched(42). }",
        42,
    );
    assert_returned(
        "let List = fn(x) x; let Old = List;
         let f = fn(List(_) as xs) missing; let any = fn(x) missing;
         let List = fn(x) x;
         case (f, any) {
             (fn(List(_)), _) | (_, fn(Old(_))) => 0,
             (fn(Old(_)), fn(_)) => 42
         }",
        42,
    );
}

#[test]
fn test_signature_member_patterns() {
    assert_returned(
        "let fn(..) { from_str, .. } = Int;
         case from_str { fn(_) => 42 }",
        42,
    );
    assert_returned(
        "let plain = fn(x) x;
         let Empty = fn() unit; let Empty = mod {};
         case (plain, Empty) {
             (fn(..) { .. }, _) | (fn(_) {}, _) => 0,
             (fn(..), fn(..) { .. }) => 42
         }",
        42,
    );
    assert_returned(
        "let A = fn(x) x; let A = mod { let answer = 42; let other = 0; };
         case A {
             fn() { .. } | fn(_) { answer = _ } | fn(_) { answer = 0, .. } => 0,
             fn(_) { answer, .. } as f => f(answer).
         }",
        42,
    );
    assert_returned(
        "let plain = fn(fn(..)) unit;
         let constrained = fn(fn(..) { answer, .. }) answer;
         case (plain, constrained) {
             (fn(fn(..) { .. }), _) => 0,
             (fn(fn(..)), fn(fn(..) { answer = _, .. })) => 42
         }",
        42,
    );
}

#[test]
fn test_signature_patterns_do_not_resolve_shadowed_constructors() {
    assert_returned(
        "let T = fn(value) unit;
         let f = fn((T,), T(..)) unit;
         case f {
             fn(.., T(..)) => 0,
             fn(_, _) => 42
         }",
        42,
    );
}

#[test]
fn test_rest_matches_zero_or_more_fields() {
    assert_returned(
        "let S = fn(a, b, c) missing;
         let (S(1, .., x), .., y) = (S(1, 2, 20), 22);
         case S { fn(_, _, _, _, ..) => 0, fn(.., _) => { x + y } }",
        42,
    );
    assert_returned("case () { (..) => 42 }", 42);
    for patt in [
        "..",
        "(.., ..)",
        "S(.. as x)",
        "fn(.., _, ..)",
        "(. .,)",
        "_(. .)",
        "_(A(..), .., ..)",
    ] {
        let source = format!("case 0 {{ _ => 42, {patt} => 0 }}");
        assert!(parse_expr(&source).is_err(), "{source}");
    }
}

#[test]
fn test_struct_wildcard_matches_structs_and_primitives_without_forcing() {
    assert_returned(
        "let Empty = fn() missing;
         let anonymous = (fn(value) missing)(40);
         case (Empty(), anonymous, 2, unit) {
             (_(..), _(..) as x, _() as n, _(..,)) => { x.value + n }
             _ => 0
         }",
        42,
    );
}

#[test]
fn test_struct_wildcard_does_not_match_other_values() {
    for value in ["(42,)", "fn() missing", "Int"] {
        let source = format!("case ({value}) {{ _(..) as x => 0, _ => 42 }}");
        assert_returned(&source, 42);
    }

    assert_error(
        "let _(..) as x = (42,); missing",
        "Pattern _(..) as x did not match value (42,)",
    );
}

#[test]
fn test_struct_wildcard_destructures_arguments_and_members() {
    assert_returned(
        "let A = fn(value) missing;
         let B = fn(head, ignored, tail) { let extra = 2; missing };
         case B(A(40), 0, 2) {
             _() => 0,
             _(_, _) => 0,
             _(B(..), ..) => 0,
             _(A(0), ..) => 0,
             _(A(x), .., y) { extra = 2, .. } => { x + y }
             _ => 0
         }",
        42,
    );
    assert_returned(
        "let A = fn(value) missing;
         let B = fn(left, right) missing;
         let B(_(x), y) = B(A(40), 2);
         x + y",
        42,
    );
}

#[test]
fn test_struct_wildcard_in_parameter_and_signature_patterns() {
    assert_returned(
        "let Box = fn(value) missing;
         let named = fn(Box(_)) missing;
         let primitive = fn(Int() as n) n;
         let any_struct = fn(_(..) as x) x.value;
         let any_value = fn(_) missing;
         case (named, any_struct, any_value, primitive) {
             (_, _, fn(_(..)), _) => 0,
             (fn(_(..)), fn(_(..)) as run, _, fn(_(..)) as num) => { run(Box(40)). + num(2). }
             _ => 0
         }",
        42,
    );
}

#[test]
fn test_struct_wildcard_in_signatures_checks_argument_patterns() {
    assert_returned(
        "let A = fn(value) missing;
         let B = fn(first, last) missing;
         let named = fn(B(A(_), _)) missing;
         let unnamed = fn(_(A(_), _)) missing;
         case (named, unnamed) {
             (fn(_(A(_))), _) => 0,
             (_, fn(B(A(_), _))) => 0,
             (fn(_(B(..), ..)), _) => 0,
             (fn(_(A(..), ..)), fn(_(A(_), _))) => 42,
             _ => 0
         }",
        42,
    );
    let errors = parse_expr("case 0 { fn(_(x)) => 42 }")
        .unwrap_err()
        .join("\n");
    assert!(
        errors.contains("Cannot bind to parameter inside a function signature pattern"),
        "{errors}"
    );
}

#[test]
fn test_alternatives_try_in_order_and_discard_failed_bindings() {
    assert_returned("case (0, 42) { (x, 0) | (0, x) | (_, x) => x, _ => 1 }", 42);
    assert_returned("case (42, 7) { (x, _) | (_, x) => x }", 42);
    assert_returned("case (1, 2) { (3, _) | (4, _) => 0, _ => 42 }", 42);
    assert_returned("case 42 { 0 | _ => 42 }", 42);
}

#[test]
fn test_alternative_separator_is_contextual() {
    assert_returned("case (1, 42) { (0, or) | (1, or) => or }", 42);
    assert_returned("case 42 { | | | => | }", 42);
}

#[test]
fn test_constructor_union_dispatches_in_patterns() {
    assert_returned(
        "let Left = fn(x) missing;
         let Right = fn(x) { let probe = missing; };
         let Left(x) + Right(x) { probe = 0, .. } = Left(42);
         case Left(x) {
             Left(0) | Right(_) + Bool() => 0,
             Left(0 | 1) + Right(_) => 0,
             (Right(_) + Left(_)) as item => { item.x + 0 }
             _ => 0
         }",
        42,
    );
    assert_returned(
        "let left = fn(x) missing; let right = fn(x) missing;
         let extract = fn(left(x) + right(x)) x;
         extract(right(42)).",
        42,
    );
    assert_returned("case 42 { + => + }", 42);
}

#[test]
fn test_constructor_union_rejects_invalid_branches() {
    for patt in ["Int() + _()", "Int() + (Bool() | Char())", "Int() + Bool"] {
        let errors = parse_expr(&format!("case 0 {{ {patt} => 42 }}")).unwrap_err();
        assert!(
            errors
                .join("\n")
                .contains("Expected a named constructor pattern"),
            "{errors:?}"
        );
    }
    for (patt, message) in [
        ("A(x) + B(y)", "Expected matching bind names"),
        ("A(opl 1 x) + B(x)", "Expected matching bind annotations"),
    ] {
        let errors = parse_expr(&format!("case 0 {{ {patt} => 42 }}")).unwrap_err();
        assert!(errors.join("\n").contains(message), "{errors:?}");
    }
    let source = "let Ns = fn(Ctor) unit; let ns = Ns(Int);
                  case true { Bool() + Int() + ns.Ctor() => 0, _ => 42 }";
    let error = assert_error(source, "Duplicate constructor `ns.Ctor`");
    assert_eq!(&source[error.primary_span.into_range()], "ns.Ctor()");
    assert_eq!(&source[error.related_labels[0].span.into_range()], "Int()");
    assert_error(
        "case true { Bool() + Unknown() => 0 }",
        "Constructor `Unknown` not found",
    );
    assert_error(
        "let Number = #{Int()}; case true { Bool() + Number(..) => 0 }",
        "`Number` is not a constructor",
    );
}

#[test]
fn test_constructor_unions_in_signatures_match_by_constructor() {
    assert_returned(
        "let A = fn(x) unit; let Alias = A;
         let accept = fn((Bool() + A(42)) as value) value;
         case accept {
             fn(A(0) + Bool()) => 0,
             fn(A(_)) => 0,
             fn(Alias(_) + Bool()) => { let A(n) = accept(A(42)).; n }
             _ => 0
         }",
        42,
    );
}

#[test]
fn test_case_arm_arrow_is_contextual() {
    assert_returned("let => = +; case (1 => 2) { 3 => (40 => 2) }", 42);
    assert_returned("case 42 { => => => }", 42);
    assert_returned("let => = ==; case 42 { n if (n => 42) => n }", 42);
}

#[test]
fn test_case_arm_separators_and_block_exception() {
    assert_returned("case (20, 22) { 0 => 0, (x, y) => x + y, }", 42);
    assert_returned("case (20, 22) { 0 => { 0 } (x, y) => x + y }", 42);
    assert_returned("case 1 { 0 => { 0 }, _ => { let n = 42; n }, }", 42);
    assert_returned("case 0 { 0 => { fn(x) x }(42)., _ => 0 }", 42);
    for source in [
        "case (20, 22) { 0 => 0 (x, y) => x + y }",
        "case 1 { 0 => (0) x => (x) }",
        "case 1 { 0 => fn(x) x (p) => p }",
        "case 1 { 0 => if true { 0 } else { 1 } _ => 42 }",
        "case 0 { 0 => { fn(x) x }(42). _ => 0 }",
        "case 0 { 0 => 42,, }",
        "case 0 { 0 => 42; _ => 0 }",
        "case 0 { 0 => { 42 }; _ => 0 }",
        "case 0 { 0 => 42; }",
    ] {
        assert!(parse_expr(source).is_err(), "{source}");
    }
}

#[test]
fn test_case_arm_guards_use_pattern_bindings() {
    assert_returned(
        "let Arg = fn(n) missing;
         let Struct = fn(arg, extra) missing;
         case Struct(Arg(100), unit) {
             Struct(Arg(n), ..) if n == 99 => missing,
             Struct(Arg(n), ..) if n == 100 => { n - 58 }
             _ => missing
         }",
        42,
    );
}

#[test]
fn test_case_arm_guards_run_only_after_a_match_and_do_not_leak_bindings() {
    assert_returned(
        "let n = 42;
         case 0 {
             1 if missing => missing,
             n if false => missing,
             _ => n
         }",
        42,
    );
    assert_error("case 42 { _ if false => missing }", "No pattern matched");
}

#[test]
fn test_case_arm_guards_use_the_patterns_operator_fixities() {
    assert_returned(
        "case (1, -, 10) {
             (0, opr 30 sub, n) | (1, opr 30 sub, n) if n sub 3 sub 2 == 9 => 42,
             _ => 0
         }",
        42,
    );
}

#[test]
fn test_case_arm_guards_use_the_first_matching_alternative() {
    assert_returned(
        "case (0, 42) {
             (n, _) | (_, n) if n == 42 => 0,
             (_, n) => n
         }",
        42,
    );
}

#[test]
fn test_case_arm_guards_report_evaluation_errors_and_require_boolean_values() {
    let source = "case 42 { n if n + 1 => 0, _ => 1 }";
    let error = assert_error(source, "Expected a boolean guard, but got 43");
    assert_eq!(&source[error.primary_span.into_range()], "n + 1");
    assert_error(
        "case 42 { _ if missing => 0, _ => 42 }",
        "Variable `missing` not found",
    );
}

#[test]
fn test_case_arm_guards_are_not_part_of_patterns_elsewhere() {
    for source in [
        "case 42 { n if => n }",
        "let n if true = 42 n",
        "fn(n if true) n",
    ] {
        assert!(parse_expr(source).is_err(), "{source}");
    }
}

#[test]
fn test_alternatives_compare_bindings_by_name_not_position() {
    assert_returned("case (1, 7, 49) { (0, x, y) | (1, y, x) => { x - y } }", 42);
}

#[test]
fn test_rejects_inconsistent_alternatives_even_if_unused() {
    for (source, messages) in [
        (
            "case 0 { 0 => 42, (x, _) | (_, _) => 1 }",
            &["Expected 1 names to bind to, but got 0"][..],
        ),
        (
            "let Box = fn(x) x; let f = fn(Box(x | y)) x; 42",
            &["Expected matching bind names: expected x, but got y"],
        ),
        (
            "let _ | (_ as a) = 42; 42",
            &["Expected 0 names to bind to, but got 1"],
        ),
        (
            "case (-, +, *, 0) {
                (opr 1 sub, opl 2 add, opl 3 mul, 0) |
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
        let errors = parse_expr(source).unwrap_err().join("\n");
        for message in messages {
            assert!(errors.contains(message), "{errors}");
        }
    }
}

#[test]
fn test_alias_captures_original_struct_without_forcing() {
    assert_returned(
        "let Box = fn(item) missing;
         let old = Box((1, 22));
         case old {
             Box((2 | 3, x)) as whole => 0,
             Box((0 | 1, x)) as whole => { case whole.item { (_, y) => { x + y - 2 } } }
         }",
        42,
    );
    assert_returned("case 21 { 20 | 21 as y as x => { x + y } }", 42);
}

#[test]
fn test_alias_and_alternatives_work_in_parameters_let_and_fields() {
    assert_returned(
        "let f = fn(((0, x) | (1, x)) as arg) {
             let ((0, y) | (1, y)) as pair = arg;
             let (_ignored, _) = pair;
             missing
         };
         let applied = f((1, 21));
         applied.x + applied.y",
        42,
    );
    assert_returned(
        "let f = fn(_ as arg) { let (_, _) as pair = arg; missing };
         case f((0, 42)).pair { (_, _answer) => _answer }",
        42,
    );
}

#[test]
fn test_alias_and_alternatives_work_in_let_bind() {
    assert_returned(
        "let Identity = fn(value) { let bind = fn(next) next(value).; };
         let ((0, x) | (1, x)) as whole <- Identity((1, 21));
         case whole { (_, y) => { x + y } }",
        42,
    );
}

#[test]
fn test_alternatives_and_aliases_preserve_scoped_fixities() {
    assert_returned(
        "let apply = fn((0, _ as opr 1 sub) | (1, _ as opr 1 sub)) { 43 sub 3 sub 2 };
         apply((1, -)).",
        42,
    );
    assert_returned(
        "case (42, 1) { (0 as opl 1 op, _) | (1, _ as opl 1 op) => 0, _ => 42 }",
        42,
    );
    assert_error(
        "case (42, -) { (_ as opl 1 op, _) | (_, _ as opl 1 op) => 0 }",
        "Expected an operator",
    );
}

#[test]
fn test_let_destructures_against_outer_constructor_without_forcing() {
    assert_returned(
        "let Box = fn(x) { missing };
         let Alias = Box;
         let (Alias, Alias((x, (), 7))) = (20, Box((22, unit, 7)));
         Alias + x",
        42,
    );
}

#[test]
fn test_let_pattern_requires_a_complete_match() {
    for source in [
        "let (x, y) = (42,); missing",
        "let (x, 0) = (42, 1); missing",
        "let Box = fn(x) x; let old = Box(42); let Box = fn(x) x; let Box(y) = old; missing",
    ] {
        let error = assert_error(source, "did not match value");
        assert!(
            error
                .related_labels
                .iter()
                .any(|l| l.text.contains("Initializer supplied here"))
        );
    }
}

#[test]
fn test_parameter_patterns_match_at_application_and_keep_positional_args() {
    let error = assert_error(
        "let f = fn((x, y)) missing; let unused = f(0); 42",
        "Pattern (x, y) did not match value 0",
    );
    assert!(
        error
            .related_labels
            .iter()
            .any(|l| l.text.contains("Argument passed here"))
    );
    assert_returned(
        "let f = fn((x, y), 7) missing;
         let f((a, b), tag) = f((20, 15), 7);
         a + b + tag",
        42,
    );
}

#[test]
fn test_argument_evaluation_error_does_not_get_a_pattern_label() {
    let error = assert_error(
        "let f = fn((x, y)) x; f(missing).",
        "Variable `missing` not found",
    );
    assert!(error.related_labels.is_empty(), "{error:?}");
}

#[test]
fn test_parameter_constructor_lookup_uses_definition_scope() {
    assert_returned(
        "let Box = fn(x) missing;
         let old = Box(22);
         let f = fn(n, Box(x)) { n + x };
         let Box = fn(x) missing;
         f(20, old).",
        42,
    );
}

#[test]
fn test_later_parameter_patterns_see_earlier_bindings() {
    let source = "let Point = fn(T, T(..) as x, T(..) as y) unit;
                  let Box = fn(value) unit;
                  let Other = fn(value) unit;";
    assert_returned(
        &format!("{source} let p = Point(Box, Box(20), Box(22)); p.x.value + p.y.value"),
        42,
    );
    assert_error(
        &format!("{source} Point(Box, Box(20), Other(22))"),
        "Pattern T(..) as y did not match value Other(value=22)",
    );
}

#[test]
fn test_earlier_parameters_shadow_constructors_only_in_patterns() {
    assert_returned(
        "let T = fn(value) unit;
         let f = fn(T, T(x), n) { x + n };
         let Other = fn(value) unit;
         let T = 2;
         f(Other, Other(40), T).",
        42,
    );
    assert_error(
        "let T = fn(value) unit;
         let f = fn(T, T(x)) x;
         f(20, T(42)).",
        "Pattern T(x) did not match value T(value=42)",
    );
}

#[test]
fn test_recursive_closure_parameter_patterns_use_peers_and_nested_operator_fixity() {
    assert_returned(
        "let {
            apply = fn(Tag((opr 1 sub, n))) { n sub 3 sub 2 };
            Tag = fn(x) missing
         }
         apply(Tag((-, 10))).",
        9,
    );
}
