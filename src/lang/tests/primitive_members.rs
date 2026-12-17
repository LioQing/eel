use super::*;

#[test]
fn integer_methods_handle_signs_and_full_width_values() {
    for (source, expected) in [
        ("(-7).div_ceil(3).", Prim::Int(-2)),
        ("(-7).div_euclid(3).", Prim::Int(-3)),
        ("(-12).gcd(18).", Prim::Int(6)),
        ("(-12).lcm(18).", Prim::Int(36)),
        ("0u.lcm(0u).", Prim::Uint(0)),
        ("(-2).mod_pow(3, 5).", Prim::Int(2)),
        (
            "18446744073709551614u.mod_pow(2, 18446744073709551615u).",
            Prim::Uint(1),
        ),
        ("0u.wrapping_sub(1u).", Prim::Uint(u64::MAX)),
        ("0u.saturating_sub(1u).", Prim::Uint(0)),
        ("(-1).count_ones().", Prim::Uint(64)),
        ("1u.rotate_right(65).", Prim::Uint(1 << 63)),
        (
            "18446744073709551615u.isqrt().",
            Prim::Uint(u32::MAX.into()),
        ),
        ("1024.ilog2().", Prim::Uint(10)),
    ] {
        assert_eq!(eval(source).unwrap(), Value::Prim(expected), "{source}");
    }
    assert_error("1.mod_pow(1, 0).", "positive modulus");
    assert_error("0u.ilog2().", "positive value");
    assert_error("9223372036854775807.lcm(2).", "overflow");
}

#[test]
fn test_primitive_operator_members_without_the_prelude() {
    for (source, expected) in [
        ("40.add(2).", "42"),
        ("44.sub(2).", "42"),
        ("21u.mul(2u).", "42u"),
        ("84.0.div(2.0).", "42"),
        ("43.mod(42).", "1"),
        ("5.5.mod(2.0).", "1.5"),
        ("6.bit_and(3).", "2"),
        ("40.bit_or(2).", "42"),
        ("63u.bit_xor(21u).", "42u"),
        ("21.shl(1u).", "42"),
        ("84u.shr(1).", "42u"),
        ("unit.eq(unit).", "true"),
        ("true.ne(false).", "true"),
        ("3.gt(2).", "true"),
        ("'a'.lt('b').", "true"),
        ("3.ge(3).", "true"),
        ("3.le(3).", "true"),
        ("true.and(false).", "false"),
        ("true.or(false).", "true"),
        ("true.not().", "false"),
        ("0u.complement().", "18446744073709551615u"),
        ("let add = 40.add; let pending = add(2); pending.", "42"),
        ("let pending = 1.div(0); 42", "42"),
    ] {
        let expr = fixity::resolve(parse_expr(source).unwrap(), &[]);
        let result = interp::eval(&expr, primitive_env()).unwrap();
        assert_eq!(result.to_string(), expected, "{source}");
    }

    let source = "9223372036854775807.add(1).";
    let error = assert_error(source, "Integer overflow");
    assert_eq!(
        &source[error.primary_span.into_range()],
        "9223372036854775807.add"
    );
    assert_error("1.add().", "Expected 1 arguments");
    assert_error("true.not(false).", "Expected 0 arguments");
}

#[test]
fn test_primitive_conversions() {
    for (source, expected) in [
        ("1.to_float().", Prim::Float(1.0)),
        ("2u.to_int().", Prim::Int(2)),
        ("3.to_uint().", Prim::Uint(3)),
        ("4.to_char().", Prim::Char('\u{4}')),
        ("-3.9.to_int().", Prim::Int(-3)),
        ("65.9.to_uint().", Prim::Uint(65)),
        ("65.9.to_char().", Prim::Char('A')),
        ("65u.to_char().", Prim::Char('A')),
        ("'🦀'.to_int().", Prim::Int(129408)),
        ("'A'.to_float().", Prim::Float(65.0)),
        ("'A'.to_uint().", Prim::Uint(65)),
        ("'A'.to_char().", Prim::Char('A')),
        ("3.0.to_float().", Prim::Float(3.0)),
        ("((40 + 2).to_float().).to_uint().", Prim::Uint(42)),
    ] {
        assert_eq!(eval(source).unwrap(), Value::Prim(expected), "{source}");
    }
}

#[test]
fn test_primitive_methods_are_bound_to_the_receiver_and_evaluated_with_dot() {
    assert_returned("let convert = 42u.to_int; convert().", 42);
    assert_returned("let pending = 2.add(42); pending.b", 42);
    assert_returned("let invalid = -1.to_uint(); 42", 42);
    assert!(matches!(eval("4.to_char()").unwrap(), Value::Struct(_)));
    assert_error("1.to_float(2).", "Expected 0 arguments");
}

#[test]
fn test_invalid_primitive_conversions_report_the_value_type_and_reason() {
    for (source, expected) in [
        (
            "-1.to_uint().",
            "Cannot convert `-1` from int to uint: value is out of range",
        ),
        (
            "9223372036854775808u.to_int().",
            "Cannot convert `9223372036854775808u` from uint to int: value is out of range",
        ),
        ("9223372036854775808.0.to_int().", "out of range"),
        ("18446744073709551616.0.to_uint().", "out of range"),
        (
            "1e999.to_int().",
            "Cannot convert `inf` from float to int: value is not finite",
        ),
        (
            "(1e999 - 1e999).to_uint().",
            "Cannot convert `NaN` from float to uint: value is not finite",
        ),
        ("55296.to_char().", "not a Unicode scalar value"),
        ("1114112u.to_char().", "not a Unicode scalar value"),
        ("4294967361u.to_char().", "not a Unicode scalar value"),
    ] {
        assert_error(source, expected);
    }

    let source = "let x = (1 - 4); x.to_uint().";
    let error = assert_error(
        source,
        "Cannot convert `-3` from int to uint: value is out of range",
    );
    assert_eq!(&source[error.primary_span.into_range()], "x.to_uint");
}

#[test]
fn test_primitive_conversion_boundaries() {
    for (source, expected) in [
        ("-9223372036854775808.0.to_int().", Prim::Int(i64::MIN)),
        (
            "9223372036854774784.0.to_int().",
            Prim::Int(9_223_372_036_854_774_784),
        ),
        (
            "18446744073709549568.0.to_uint().",
            Prim::Uint(18_446_744_073_709_549_568),
        ),
        ("1114111.to_char().", Prim::Char(char::MAX)),
    ] {
        assert_eq!(eval(source).unwrap(), Value::Prim(expected), "{source}");
    }
}

#[test]
fn test_unknown_primitive_members_report_the_field_name() {
    for (source, ty, field) in [
        ("42.missing", "int", "missing"),
        ("42.value", "int", "value"),
        ("true.abs", "bool", "abs"),
        ("true.to_int", "bool", "to_int"),
        ("unit.to_float", "unit", "to_float"),
        ("1.0.complement", "float", "complement"),
    ] {
        let diagnostic = assert_error(
            source,
            &format!("Primitive type `{ty}` has no field `{field}`"),
        );
        assert_eq!(&source[diagnostic.primary_span.into_range()], field);
    }
}

#[test]
fn test_integer_utility_methods() {
    for (source, expected) in [
        ("-42.abs().", Prim::Int(42)),
        ("-10.signum().", Prim::Int(-1)),
        ("0.signum().", Prim::Int(0)),
        ("10.signum().", Prim::Int(1)),
        ("-7.rem_euclid(3).", Prim::Int(2)),
        ("-7.rem_euclid(-3).", Prim::Int(2)),
        ("3.min(-1).", Prim::Int(-1)),
        ("3.max(-1).", Prim::Int(3)),
        ("3u.min(1u).", Prim::Uint(1)),
        ("3u.max(1u).", Prim::Uint(3)),
    ] {
        assert_eq!(eval(source).unwrap(), Value::Prim(expected), "{source}");
    }
}

#[test]
fn test_float_utility_methods() {
    for (source, expected) in [
        ("-1.2.floor().", Prim::Float(-2.0)),
        ("-1.2.ceil().", Prim::Float(-1.0)),
        ("-1.5.round().", Prim::Float(-2.0)),
        ("1.5.round().", Prim::Float(2.0)),
        ("-1.2.abs().", Prim::Float(1.2)),
        ("9.0.sqrt().", Prim::Float(3.0)),
        ("-0.0.signum().", Prim::Float(-1.0)),
        ("0.0.signum().", Prim::Float(1.0)),
        ("(-1.0.sqrt().).signum()..is_nan().", Prim::Bool(true)),
        ("-1e999.signum().", Prim::Float(-1.0)),
        ("1.0.is_finite().", Prim::Bool(true)),
        ("1e999.is_finite().", Prim::Bool(false)),
        ("(-1.0.sqrt().).is_finite().", Prim::Bool(false)),
        ("1e999.is_nan().", Prim::Bool(false)),
        ("4.0.min(3.0).", Prim::Float(3.0)),
        ("4.0.max(3.0).", Prim::Float(4.0)),
        ("4.0.min(-1.0.sqrt().).", Prim::Float(4.0)),
        ("-1.0.sqrt()..max(4.0).", Prim::Float(4.0)),
        (
            "-1.0.sqrt()..min(-1.0.sqrt().)..is_nan().",
            Prim::Bool(true),
        ),
        ("0.0.clamp(1.0, 3.0).", Prim::Float(1.0)),
        ("2.0.clamp(1.0, 3.0).", Prim::Float(2.0)),
        ("4.0.clamp(1.0, 3.0).", Prim::Float(3.0)),
        ("2.0.clamp(3.0, 3.0).", Prim::Float(3.0)),
        ("-1.0.sqrt()..clamp(1.0, 3.0)..is_nan().", Prim::Bool(true)),
    ] {
        assert_eq!(eval(source).unwrap(), Value::Prim(expected), "{source}");
    }
}

#[test]
fn test_character_classification() {
    for (source, expected) in [
        ("'\\n'.is_whitespace().", true),
        ("'\\0'.is_whitespace().", false),
        ("'λ'.is_alphabetic().", true),
        ("'🦀'.is_alphabetic().", false),
        ("'8'.is_ascii_digit().", true),
        ("'８'.is_ascii_digit().", false),
    ] {
        assert_eq!(
            eval(source).unwrap(),
            Value::Prim(Prim::Bool(expected)),
            "{source}"
        );
    }
}

#[test]
fn test_primitive_method_arguments_match_at_application() {
    for (call, value) in [
        ("1.div(false)", "false"),
        ("1.cmp(2u)", "2u"),
        ("1.checked_add(2u)", "2u"),
        ("'1'.to_digit(10.0)", "10.0"),
        ("let div = 42.div; div(false)", "false"),
    ] {
        let source = format!("let pending = {{ {call} }}; 42");
        let diagnostic = assert_error(&source, "did not match value");
        assert!(diagnostic.related_labels.iter().any(|label| {
            &source[label.span.into_range()] == value && label.text == "Argument passed here"
        }));
    }
    assert_returned(
        "let Int = unit; let add = 40.add; let other = 1.add; add(2).",
        42,
    );
    assert_returned("let fn(Int()) as add = 40.add; add(2).", 42);
}

#[test]
fn test_primitive_utilities_report_invalid_values_when_forced() {
    for (source, message) in [
        ("(-9223372036854775807 - 1).abs().", "Integer overflow"),
        (
            "(-9223372036854775807 - 1).rem_euclid(-1).",
            "Integer overflow",
        ),
        ("3.rem_euclid(0).", "Zero divisor"),
        ("1.0.clamp(3.0, 2.0).", "min <= max"),
        ("1.0.clamp(-1.0.sqrt()., 2.0).", "min <= max"),
        ("1.0.clamp(0.0, -1.0.sqrt().).", "min <= max"),
    ] {
        assert_error(source, message);
    }
    assert_returned("let pending = 1.min(2u); 42", 42);
    assert_error("1.min(2u).", "did not match value");

    let source = "1.0.clamp(3.0, 2.0).";
    let diagnostic = assert_error(source, "min <= max");
    assert_eq!(&source[diagnostic.primary_span.into_range()], "1.0.clamp");
}
