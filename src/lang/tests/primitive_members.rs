use super::*;

#[test]
fn test_primitive_operator_members_without_the_prelude() {
    for (source, expected) in [
        ("40.add(2).", "42"),
        ("44.sub(2).", "42"),
        ("21u.mul(2u).", "42u"),
        ("84.0.div(2.0).", "42"),
        ("43.mod(42).", "1"),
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
        let result = interp::eval(&expr, builtin::env()).unwrap();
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
        ("true.to_int().", "conversion is not supported"),
        ("unit.to_float().", "conversion is not supported"),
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
    let source = "42.missing";
    let diagnostic = assert_error(source, "Primitive type `int` has no field `missing`");
    assert_eq!(&source[diagnostic.primary_span.into_range()], "missing");
}
