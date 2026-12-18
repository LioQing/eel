use super::*;

fn assert_bool(src: &str, expected: bool) {
    assert_eq!(
        eval(src).unwrap(),
        Value::Prim(Prim::Bool(expected)),
        "{src}"
    );
}

#[test]
fn test_standard_infix_and_prefix_application_syntax() {
    for (a, op, b, expected) in [
        ("40", "+", "2", "42"),
        ("44", "-", "2", "42"),
        ("21", "*", "2", "42"),
        ("84", "/", "2", "42"),
        ("43", "%", "42", "1"),
        ("40u", "+", "2u", "42u"),
        ("44u", "-", "2u", "42u"),
        ("21u", "*", "2u", "42u"),
        ("85u", "/", "2u", "42u"),
        ("43u", "%", "42u", "1u"),
        ("18446744073709551614u", "+", "1u", "18446744073709551615u"),
    ] {
        for src in [format!("{a} {op} {b}"), format!("{op}({a}, {b}).")] {
            assert_eq!(eval(&src).unwrap().to_string(), expected, "{src}");
        }
    }
}

#[test]
fn primitive_fast_path_follows_the_definition_not_the_spelling() {
    assert_returned("let opl 70 + = fn(x, y) { x - y }; 50 + 8", 42);
    assert_returned("let opl 70 + = -; 50 + 8", 42);
}

#[test]
fn test_standard_operators_dispatch_to_user_defined_fields() {
    let number = "let Number = fn(value) {
        let add = fn(rhs) value.add(rhs.value).;
        let eq = fn(rhs) value.eq(rhs.value).;
        let not = fn() value.eq(0).;
        let complement = fn() value.complement().;
    };";
    for (expr, expected) in [
        ("Number(40) + Number(2)", "42"),
        ("+(Number(40), Number(2)).", "42"),
        ("Number(42) == Number(42)", "true"),
        ("not(Number(0)).", "true"),
        ("complement(Number(0)).", "-1"),
    ] {
        let source = format!("{number} {expr}");
        assert_eq!(eval(&source).unwrap().to_string(), expected, "{source}");
    }
}

#[test]
fn test_operator_dispatch_requires_a_callable_left_member() {
    let source = "let Box = fn() unit; Box() + 2";
    let error = assert_error(source, "Struct `Box` has no field `add`");
    assert_eq!(&source[error.primary_span.into_range()], "+");
    let definition = &error.related_labels[0];
    assert_eq!(definition.span.into_range(), 12..14);
    assert_eq!(definition.text, "Constructor defined here");
    assert_error("let Box = fn(add) unit; Box(1) + 2", "Expected a function");
    assert_error(
        "let Box = fn(add) unit; Box(fn() 1) + 2",
        "Expected 0 arguments",
    );
    assert_error(
        "let Box = fn(add) unit; 1 + Box(fn(x) x)",
        "Pattern Int() as b did not match",
    );
}

#[test]
fn test_comparisons_in_infix_and_call_syntax() {
    for (a, op, b, expected) in [
        ("1", "!=", "2", true),
        ("1", "!=", "1", false),
        ("1.0", "!=", "2.0", true),
        ("0.0", "!=", "-0.0", false),
        ("unit", "!=", "unit", false),
        ("unit", "<=", "unit", true),
        ("false", "<", "true", true),
        ("1", "==", "1", true),
        ("18446744073709551615u", ">", "9223372036854775808u", true),
        ("7u", "<", "10u", true),
        ("'a'", "<=", "'a'", true),
        ("'a'", "<", "'🦀'", true),
        ("'🦀'", ">=", "'🦀'", true),
        ("'a'", "!=", "'b'", true),
        ("true", "==", "true", true),
        ("true", "==", "false", false),
        ("true", "!=", "false", true),
    ] {
        assert_bool(&format!("{a} {op} {b}"), expected);
        assert_bool(&format!("{op}({a}, {b})."), expected);
    }
}

#[test]
fn test_comparison_type_errors_in_infix_and_prefix_calls() {
    for (a, op, b, expected) in [
        ("1", "!=", "1.0", "Pattern Int() as b did not match"),
        ("1", "==", "1.0", "Pattern Int() as b did not match"),
        ("1u", "==", "1", "Pattern Uint() as b did not match"),
        ("true", "==", "1", "Pattern Bool() as b did not match"),
        ("'a'", "<", "97u", "Pattern Char() as b did not match"),
        ("false", "<", "1", "Pattern Bool() as b did not match"),
    ] {
        for src in [format!("{a} {op} {b}"), format!("{op}({a}, {b}).")] {
            assert_error(&src, expected);
        }
    }
}

#[test]
fn test_inequality_mixed_precedence_and_associativity() {
    for (src, expected) in [
        ("2 * 3 + 4 != 10", false),
        ("10 != 2 + 3 * 4", true),
        ("1 + 2 != 4 * 2", true),
        ("true != 2 < 3", false),
        ("1 < 2 != 3 < 4", false),
        ("4 < 3 != 2 + 1 < 4", true),
        ("2 != 2 != false", false),
        ("2 == 2 != false", true),
        ("1 != 2 == false", false),
        ("1.0 + 2.0 != 3.0 * 1.0", false),
        ("2 * (3 + 4) != 10", true),
        ("!=(2 * 3 + 4, 10).", false),
    ] {
        assert_bool(src, expected);
    }
}

#[test]
fn test_unsigned_arithmetic_errors() {
    for (src, message) in [
        ("18446744073709551615u + 1u", "Unsigned integer overflow"),
        ("18446744073709551615u * 2u", "Unsigned integer overflow"),
        ("0u - 1u", "Unsigned integer underflow"),
        ("1u / 0u", "Cannot divide 1u by 0u"),
        ("1u % 0u", "Cannot modulo 1u by 0u"),
        ("1u + 1", "Pattern Uint() as b did not match"),
        ("1.0 + 1u", "Pattern Float() as b did not match"),
    ] {
        assert_error(src, message);
    }
}

#[test]
fn test_integer_bitwise_operators_in_infix_and_call_syntax() {
    for (a, op, b, expected) in [
        ("-1", "&", "42", "42"),
        ("40", "|", "2", "42"),
        ("-1", "^", "42", "-43"),
        ("18446744073709551615u", "&", "42u", "42u"),
        ("40u", "|", "2u", "42u"),
        ("63u", "^", "21u", "42u"),
        ("21", "<<", "1", "42"),
        ("1", "<<", "63u", "-9223372036854775808"),
        ("21u", "<<", "1u", "42u"),
        ("2u", "<<", "63", "0u"),
        ("-8", ">>", "2u", "-2"),
        ("42", ">>", "0", "42"),
        ("18446744073709551615u", ">>", "63", "1u"),
        ("84u", ">>", "1u", "42u"),
    ] {
        for src in [format!("{a} {op} {b}"), format!("{op}({a}, {b}).")] {
            assert_eq!(eval(&src).unwrap().to_string(), expected, "{src}");
        }
    }
}

#[test]
fn test_bitwise_complement() {
    for (src, expected) in [
        ("complement(0).", "-1"),
        ("complement(-1).", "0"),
        ("complement(-9223372036854775808).", "9223372036854775807"),
        ("complement(0u).", "18446744073709551615u"),
        ("complement(18446744073709551615u).", "0u"),
        ("complement(complement(42u).).", "42u"),
    ] {
        assert_eq!(eval(&src).unwrap().to_string(), expected, "{src}");
    }
    assert_bool("complement(false).", true);
    assert_bool("complement(true).", false);
}

#[test]
fn test_complement_rejects_unsupported_operand_types() {
    for operand in ["1.5", "'a'", "unit"] {
        assert_error(
            &format!("complement({operand})."),
            "has no field `complement`",
        );
    }
}

#[test]
fn test_boolean_bitwise_operators_are_eager() {
    for (src, expected) in [
        ("true & true", true),
        ("false & true", false),
        ("false | false", false),
        ("|(false, true).", true),
        ("true ^ false", true),
        ("true ^ true", false),
    ] {
        assert_bool(src, expected);
    }
    for src in ["false & missing", "true | missing"] {
        assert_error(src, "Variable `missing` not found");
    }
}

#[test]
fn test_bitwise_precedence_and_associativity() {
    for (src, expected) in [
        ("1 << 2 + 1", 8),
        ("1 << 3 & 2", 0),
        ("4 ^ 3 & 1", 5),
        ("1 | 3 ^ 1", 3),
        ("32 >> 1 << 2", 64),
    ] {
        assert_returned(src, expected);
    }
    assert_bool("1 | 2 < 4", true);
    assert_bool("false && true | true", false);
    assert_bool("case (1 | 2) { 2 | 3 => true, _ => false }", true);
}

#[test]
fn test_bitwise_rejects_invalid_operand_types_and_shift_counts() {
    for (src, message) in [
        ("1 & 1u", "Pattern Int() as b did not match"),
        ("true | 1", "Pattern Bool() as b did not match"),
        ("1.0 ^ 2.0", "has no field `bit_xor`"),
        ("1 << true", "did not match value true"),
        ("'a' >> 1", "has no field `shr`"),
        ("1u << -1", "Expected shift count for `<<` to be in 0..=63"),
        ("1 >> -1", "Expected shift count for `>>` to be in 0..=63"),
        ("1 << 64", "Expected shift count for `<<` to be in 0..=63"),
        ("1u >> 64u", "Expected shift count for `>>` to be in 0..=63"),
        (
            "<<(1, 4294967296u).",
            "Expected shift count for `<<` to be in 0..=63",
        ),
    ] {
        assert_error(src, message);
    }
}

#[test]
fn test_boolean_operators_and_not() {
    for (src, expected) in [
        ("true && true", true),
        ("true && false", false),
        ("false && true", false),
        ("false && false", false),
        ("true || true", true),
        ("true || false", true),
        ("false || true", true),
        ("false || false", false),
        ("not(true).", false),
        ("not(false).", true),
        (
            "let negate = not; let result = negate(true); result.",
            false,
        ),
        ("&&(true, false).", false),
        ("||(false, true).", true),
        ("true || false && false", true),
        ("(true || false) && false", false),
        ("2u + 3u == 5u && 'a' < 'b' || false", true),
        ("not(false). && not(3 < 2).", true),
        ("let && = fn(a, b) { a || b }; true && false", true),
        ("let || = fn(a, b) { a && b }; false || true", false),
        ("let or = ||; true or false", true),
        (
            "case (true && false) { false | true => (false || true) }",
            true,
        ),
    ] {
        assert_bool(src, expected);
    }
}

#[test]
fn test_boolean_functions_are_eager_and_require_booleans() {
    for (src, message) in [
        ("false && missing", "Variable `missing` not found"),
        ("true || missing", "Variable `missing` not found"),
        ("false && 1", "Pattern Bool() as b did not match"),
        ("true || 0u", "Pattern Bool() as b did not match"),
        ("not('a').", "has no field `not`"),
    ] {
        assert_error(src, message);
    }
}

#[test]
fn test_old_boolean_operator_names_are_not_builtins() {
    assert_error("true and false", "Variable `and` not found");
    assert_error("true or false", "Variable `or` not found");
}

#[test]
fn test_fixity_on_local_binders() {
    for (src, expected) in [
        ("let f = fn(opr 1 sub) { 10 sub 3 sub 2 }; f(-).", 9),
        ("let { f = fn(opl 85 add) { 2 add 3 * 4 } } f(+).", 20),
        (
            "let wrap = fn(x) unit; case wrap((-,)) { wrap((opr 1 sub,)) => { 10 sub 3 sub 2 } }",
            9,
        ),
        (
            "let sub = -; case (1, 2) { (opr 1 sub, 0) => 0, _ => { 10 sub 3 sub 2 } }",
            5,
        ),
        (
            "let Identity = fn(value) { let bind = fn(next) next(value).; };
             let opr 1 sub <- Identity(-); 10 sub 3 sub 2",
            9,
        ),
    ] {
        assert_returned(src, expected);
    }
}

#[test]
fn test_annotated_binders_require_binary_functions() {
    for src in [
        "let f = fn(opr 1 sub) 0; f(42).",
        "let f = fn(opr 1 sub, x) 0; 42 f 0",
        "case (42,) { (opl 1 sub,) => 0, _ => 1 }",
    ] {
        assert_error(src, "exactly 2 parameters, but got 42");
    }
}

#[test]
fn test_infix_operator_requirements() {
    for (src, message) in [
        (
            "let opl 1 op = 42; 0",
            "Expected an operator, which is a function with exactly 2 parameters, but got 42",
        ),
        (
            "let f = fn(x) { x }; let opr 1 op = f; 0",
            "Expected an operator, which is a function with exactly 2 parameters, but `op` has 1",
        ),
        (
            "let { opl 1 op = fn() { 0 } } 0",
            "Expected an operator, which is a function with exactly 2 parameters, but `op` has 0",
        ),
        (
            "let f = fn(a, b, c) { a }; 1 f 2",
            "Expected an operator, which is a function with exactly 2 parameters, but `f` has 3",
        ),
    ] {
        assert_error(src, message);
    }
}
#[test]
fn test_at_can_be_bound_as_an_operator() {
    assert_returned("let opl 2 @ = +; let a@b = 40; a@b @ 2", 42);
    assert_returned("let Int() as @ = 42; @", 42);
}
