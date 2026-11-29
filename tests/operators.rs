mod common;

use common::{
    SourceFile, assert_failure, assert_returned, assert_source_diagnostic, assert_success,
};

fn assert_bool(src: &str, expected: bool) {
    assert_returned(
        &format!("case {{ {src} }} {{ true => 1 false => 0 }}"),
        i64::from(expected),
    );
}

#[test]
fn test_builtin_infix_and_prefix_application_syntax() {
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
            let output = SourceFile::new(format!("io.print({src}).")).run();
            assert_success(&output, &format!("{expected}\n"), "");
        }
    }
}

#[test]
fn test_comparisons_in_infix_and_call_syntax() {
    for (a, op, b, expected) in [
        ("1", "!=", "2", true),
        ("1", "!=", "1", false),
        ("1.0", "!=", "2.0", true),
        ("0.0", "!=", "-0.0", false),
        ("unit", "!=", "unit", false),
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
    for (a, op, b) in [
        ("1", "!=", "1.0"),
        ("1", "==", "1.0"),
        ("1u", "==", "1"),
        ("true", "==", "1"),
        ("'a'", "<", "97u"),
        ("false", "<", "true"),
    ] {
        for src in [format!("{a} {op} {b}"), format!("{op}({a}, {b}).")] {
            let file = SourceFile::new(src);
            let output = file.run();
            assert_failure(&output, "Cannot compare");
            assert_source_diagnostic(&output, &file.0);
        }
    }
}

#[test]
fn test_builtin_precedence_and_associativity() {
    for (src, expected) in [
        ("2 * 3 + 4", 10),
        ("2 + 3 * 4", 14),
        ("20 - 3 - 2", 15),
        ("24 / 3 / 2", 4),
        ("20 / 2 * 3", 30),
        ("20 % 6 * 2", 4),
        ("20 - 3 + 2", 19),
        ("2 + 3 * 4 - 6 / 2", 11),
    ] {
        assert_returned(src, expected);
    }
    for (src, expected) in [
        ("2 * 3 + 4 == 10", true),
        ("10 == 2 + 3 * 4", false),
        ("1 + 2 < 4 * 2", true),
        ("2 * 3 >= 4 + 2", true),
        ("true == 2 < 3", true),
        ("1 < 2 == 3 < 4", true),
        ("2 == 2 == true", true),
    ] {
        assert_bool(src, expected);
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
        ("1u + 1", "Cannot add 1u and 1"),
        ("1.0 + 1u", "Cannot add 1 and 1u"),
    ] {
        let file = SourceFile::new(src);
        let output = file.run();
        assert_failure(&output, message);
        assert_source_diagnostic(&output, &file.0);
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
            let output = SourceFile::new(format!("io.print({src}).")).run();
            assert_success(&output, &format!("{expected}\n"), "");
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
        let output = SourceFile::new(format!("io.print({src}).")).run();
        assert_success(&output, &format!("{expected}\n"), "");
    }
    assert_bool("complement(false).", true);
    assert_bool("complement(true).", false);
}

#[test]
fn test_complement_rejects_unsupported_operand_types() {
    for operand in ["1.5", "'a'", "unit"] {
        let file = SourceFile::new(format!("complement({operand})."));
        let output = file.run();
        assert_failure(&output, "Expected an integer or boolean for `complement`");
        assert_source_diagnostic(&output, &file.0);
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
        assert_failure(&SourceFile::new(src).run(), "Variable `missing` not found");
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
    assert_bool("case (1 | 2) { 2 or 3 => true _ => false }", true);
}

#[test]
fn test_bitwise_rejects_invalid_operand_types_and_shift_counts() {
    for (src, message) in [
        ("1 & 1u", "Expected two integers of the same type"),
        ("true | 1", "Expected two integers of the same type"),
        ("1.0 ^ 2.0", "Expected two integers of the same type"),
        ("1 << true", "Expected integer operands for `<<`"),
        ("'a' >> 1", "Expected integer operands for `>>`"),
        ("1u << -1", "Expected shift count for `<<` to be in 0..=63"),
        ("1 >> -1", "Expected shift count for `>>` to be in 0..=63"),
        ("1 << 64", "Expected shift count for `<<` to be in 0..=63"),
        ("1u >> 64u", "Expected shift count for `>>` to be in 0..=63"),
        (
            "<<(1, 4294967296u).",
            "Expected shift count for `<<` to be in 0..=63",
        ),
    ] {
        let file = SourceFile::new(src);
        let output = file.run();
        assert_failure(&output, message);
        assert_source_diagnostic(&output, &file.0);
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
        ("let negate = not let result = negate(true) result.", false),
        ("&&(true, false).", false),
        ("||(false, true).", true),
        ("true || false && false", true),
        ("(true || false) && false", false),
        ("2u + 3u == 5u && 'a' < 'b' || false", true),
        ("not(false). && not(3 < 2).", true),
        ("let && = fn(a, b) { a || b } true && false", true),
        ("let || = fn(a, b) { a && b } false || true", false),
        (
            "case (true && false) { false or true => (false || true) }",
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
        ("false && 1", "Expected booleans for `&&`"),
        ("true || 0u", "Expected booleans for `||`"),
        ("not('a').", "Expected a boolean for `not`"),
    ] {
        let file = SourceFile::new(src);
        let output = file.run();
        assert_failure(&output, message);
        assert_source_diagnostic(&output, &file.0);
    }
}

#[test]
fn test_old_boolean_operator_names_are_not_builtins() {
    for (src, message) in [
        ("true and false", "Variable `and` not found"),
        ("true or false", "Parsing failed"),
    ] {
        assert_failure(&SourceFile::new(src).run(), message);
    }
}

#[test]
fn test_declared_associativity_and_precedence_limits() {
    for (src, expected) in [
        ("let opl 1 sub = fn(a, b) { a - b } 10 sub 3 sub 2", 5),
        ("let opr 1 sub = fn(a, b) { a - b } 10 sub 3 sub 2", 9),
        (
            "let opr 9223372036854775807 sub = fn(a, b) { a - b } 10 sub 3 sub 2",
            9,
        ),
        (
            "let opl -9223372036854775808 sub = fn(a, b) { a - b } 10 sub 3 sub 2",
            5,
        ),
    ] {
        assert_returned(src, expected);
    }
}

#[test]
fn test_custom_precedence_in_both_operator_orders() {
    for (add_prec, mul_prec, chain, expected) in [
        (5, 6, "2 mul 3 add 4", 10),
        (5, 6, "2 add 3 mul 4", 14),
        (5, 6, "2 mul 3 add 4 mul 5 add 6", 32),
        (6, 5, "2 mul 3 add 4", 14),
        (6, 5, "2 add 3 mul 4", 20),
    ] {
        assert_returned(
            &format!(
                "let opl {add_prec} add = fn(a, b) {{ a + b }}
             let opl {mul_prec} mul = fn(a, b) {{ a * b }} {chain}"
            ),
            expected,
        );
    }
    for (src, expected) in [
        ("let opl 0 add = fn(a, b) { a + b } 2 * 3 add 4", 10),
        ("let opl 0 add = fn(a, b) { a + b } 2 add 3 * 4", 14),
        ("let opl 85 add = fn(a, b) { a + b } 2 * 3 add 4", 14),
        ("let opl 85 add = fn(a, b) { a + b } 2 add 3 * 4", 20),
    ] {
        assert_returned(src, expected);
    }
}

#[test]
fn test_custom_precedence_between_builtins() {
    assert_returned("let opl 75 add = + 10 - 3 add 2 * 4", -1);
    assert_returned("let opl 55 combine = | 1 & 1 combine 1 << 2", 1);
    assert_bool("let opl -15 xor = != true || false xor true", true);
    assert_bool("let opl -15 xor = != true xor true && false", true);
}

#[test]
fn test_equal_precedence_uses_following_operator_associativity() {
    for (sub_assoc, add_assoc, expected) in [
        ("opl", "opl", 9),
        ("opr", "opr", 5),
        ("opl", "opr", 5),
        ("opr", "opl", 9),
    ] {
        assert_returned(
            &format!(
                "let {sub_assoc} 5 sub = fn(a, b) {{ a - b }}
             let {add_assoc} 5 add = fn(a, b) {{ a + b }} 10 sub 3 add 2"
            ),
            expected,
        );
    }
}

#[test]
fn test_parentheses_and_calls_override_fixity() {
    for (src, expected) in [
        ("2 * (3 + 4)", 14),
        ("(2 * 3) + 4", 10),
        ("100 - (20 - (5 - 2))", 83),
        ("((20 - 3) - 2)", 15),
        ("20 - (3 - 2)", 19),
        ("2 * ((3 + 4) * (5 - (3 - 1))) + 1", 43),
        ("let opl 1 sub = fn(a, b) { a - b } 10 sub (3 sub 2)", 9),
        ("let opr 1 sub = fn(a, b) { a - b } { (10 sub 3) sub 2 }", 5),
        (
            "let opl 5 add = fn(a, b) { a + b }
          let opl 6 mul = fn(a, b) { a * b } { (2 add 3) mul 4 }",
            20,
        ),
        ("let id = fn(x) { x } 2 * id(3). + id(4).", 10),
        ("let id = fn(x) { x } id(2 * 3 + 4).", 10),
    ] {
        assert_returned(src, expected);
    }
}

#[test]
fn test_fixity_scopes_are_lexical() {
    for (src, expected) in [
        (
            "let opl 1 sub = fn(a, b) { a - b }
          { let opr 1 sub = fn(a, b) { a - b } 10 sub 3 sub 2 } sub 3 sub 2",
            4,
        ),
        (
            "let opl 0 add = fn(a, b) { a + b }
          let nested = { let opl 85 add = fn(a, b) { a + b } 2 add 3 * 4 }
          nested + (2 add 3 * 4)",
            34,
        ),
        (
            "let opl 1 sub = fn(a, b) { a - b }
          let pair = fn(a, b) { a * 100 + b }
          pair({ let opr 1 sub = fn(a, b) { a - b } 10 sub 3 sub 2 },
               10 sub 3 sub 2).",
            905,
        ),
        (
            "let opl 1 sub = fn(a, b) { a - b }
          case 1 { 0 => { let opr 1 sub = fn(a, b) { a - b } 10 sub 3 sub 2 }
                   _ => { 10 sub 3 sub 2 } }",
            5,
        ),
        (
            "let opl 1 sub = fn(a, b) { a - b }
          let f = fn() { 10 sub 3 sub 2 }
          let opr 1 sub = fn(a, b) { a - b } f().",
            5,
        ),
        (
            "let opl 1 sub = fn(a, b) { a - b }
          let f = fn() { let opr 1 sub = fn(a, b) { a - b } 10 sub 3 sub 2 }
          f(). * 100 + (10 sub 3 sub 2)",
            905,
        ),
    ] {
        assert_returned(src, expected);
    }
}

#[test]
fn test_plain_bindings_shadow_operator_fixity() {
    for (src, expected) in [
        ("let sub = fn(a, b) { a - b } 10 sub 3 sub 2", 5),
        (
            "let opr 5 sub = fn(a, b) { a - b }
          let sub = fn(a, b) { a - b } 10 sub 3 sub 2",
            5,
        ),
        (
            "let opr 5 sub = fn(a, b) { a - b }
          let f = fn(sub) { 10 sub 3 sub 2 } f(fn(a, b) { a - b }).",
            5,
        ),
        (
            "let opr 5 sub = fn(a, b) { a - b }
          let ordinary = fn(a, b) { a - b }
          case ordinary { sub => { 10 sub 3 sub 2 } }",
            5,
        ),
        (
            "let opr 5 sub = fn(a, b) { a - b }
          let wrap = fn(value) { unit }
          case wrap(fn(a, b) { a - b }) { wrap(sub) => { 10 sub 3 sub 2 } }",
            5,
        ),
        ("let subtract = - let opr 4 - = subtract 10 - 3 - 2", 9),
        ("let add = + let opl 85 + = add 2 + 3 * 4", 20),
    ] {
        assert_returned(src, expected);
    }
}

#[test]
fn test_expressions_use_previous_binding_fixity() {
    for (src, expected) in [
        (
            "let opr 1 sub = fn(a, b) { a - b }
          let sub = { 10 sub 3 sub 2 } sub",
            9,
        ),
        (
            "let opl 1 sub = fn(a, b) { a - b }
          let opr 1 sub = { let n = { 10 sub 3 sub 2 } fn(a, b) { n } } 0 sub 0",
            5,
        ),
    ] {
        assert_returned(src, expected);
    }
}

#[test]
fn test_fixity_on_local_binders() {
    for (src, expected) in [
        ("let f = fn(opr 1 sub) { 10 sub 3 sub 2 } f(-).", 9),
        ("let { f = fn(opl 85 add) { 2 add 3 * 4 } } f(+).", 20),
        (
            "let wrap = fn(x) unit case wrap((-,)) { wrap((opr 1 sub,)) => { 10 sub 3 sub 2 } }",
            9,
        ),
        (
            "let sub = - case (1, 2) { (opr 1 sub, 0) => 0 _ => { 10 sub 3 sub 2 } }",
            5,
        ),
        (
            "let Identity = fn(value) { let bind = fn(next) next(value). unit }
             let opr 1 sub <- Identity(-) 10 sub 3 sub 2",
            9,
        ),
    ] {
        assert_returned(src, expected);
    }
}

#[test]
fn test_annotated_binders_require_binary_functions() {
    for src in [
        "let f = fn(opr 1 sub) 0 f(42).",
        "let f = fn(opr 1 sub, x) 0 42 f 0",
        "case (42,) { (opl 1 sub,) => 0 _ => 1 }",
    ] {
        assert_failure(
            &SourceFile::new(src).run(),
            "exactly 2 parameters, but got 42",
        );
    }
}

#[test]
fn test_infix_operator_requirements() {
    for (src, message) in [
        (
            "let opl 1 op = 42 0",
            "Expected an operator, which is a function with exactly 2 parameters, but got 42",
        ),
        (
            "let f = fn(x) { x } let opr 1 op = f 0",
            "Expected an operator, which is a function with exactly 2 parameters, but `op` has 1",
        ),
        (
            "let { opl 1 op = fn() { 0 } } 0",
            "Expected an operator, which is a function with exactly 2 parameters, but `op` has 0",
        ),
        (
            "let f = fn(a, b, c) { a } 1 f 2",
            "Expected an operator, which is a function with exactly 2 parameters, but `f` has 3",
        ),
    ] {
        assert_failure(&SourceFile::new(src).run(), message);
    }
}
