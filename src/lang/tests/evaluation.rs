use super::*;

#[test]
fn methods_capture_transitive_dependencies_but_do_not_skip_initializers() {
    assert_returned(
        "let Box = fn(x) {
             let read = fn() x;
             let twice = fn() { read(). + read(). };
             let apply = fn(f) f(twice().).;
         };
         let apply = Box(21).apply;
         apply(fn(x) x).",
        42,
    );
    assert_error(
        "let Box = fn() { let read = fn() 42; let bad = missing; }; Box().read().",
        "Variable `missing` not found",
    );
}

#[test]
fn test_instance_alias() {
    assert_returned(
        "let Box = fn(x) as owner {
             let add = fn(y) as call { owner.x + call.y };
             missing
         };
         let first = Box(40).add;
         let second = Box(1).add;
         first(second(1).).",
        42,
    );
    assert_returned("let Box = fn(x) as this this; Box(42)..x", 42);
    assert_error(
        "let f = fn() as me me; f().me",
        "Struct `f` has no field `me`",
    );
}

#[test]
fn test_instance_alias_reads_initialized_fields() {
    let source = "let Box = fn(value) as this {
                      let copy = this.value;
                      let { get = fn() this.copy }
                      let answer = this.get().;
                      let value = 0;
                      answer
                  };
                  let box = Box(42);";
    assert_returned(&format!("{source} box.answer"), 42);
    assert_returned(&format!("{source} box."), 42);
    assert_returned(&format!("{source} box.value"), 0);
    assert_returned(
        "let Box = fn(value) as this {
             let copy = case this { _ { value, .. } => value };
         };
         Box(42).copy",
        42,
    );
    assert_returned(
        "let Box = fn(n) as this {
             let value = if n == 0 { 41 } else { Box(n - 1).value + this.n };
         };
         Box(1).value",
        42,
    );
}

#[test]
fn test_instance_alias_reports_reentry_during_initialization() {
    let source = "let f = fn() as this { let a = this.b; let b = 42; a }; f().a";
    let error = assert_error(
        source,
        "Struct `f` cannot provide field `b` during initialization",
    );
    assert_eq!(&source[error.primary_span.into_range()], "b");
    assert_error(
        "let f = fn() as this { let a = this.; a }; f().",
        "Struct `f` cannot be forced during initialization",
    );
}

#[test]
fn test_if_evaluates_only_the_selected_branch() {
    assert_returned("if true { 40 + 2 } else { missing }", 42);
    assert_returned("if false { missing } else { 6 * 7 }", 42);
    assert_returned(
        "if false { missing } else if true { 42 } else if missing { 1 } else { 0 }",
        42,
    );
    assert_returned(
        "let x = 2;
         let y = if x + 1 < 4 {
             let x = 39;
             if x == 39 { x + 1 } else { missing }
         } else { missing };
         x + y",
        42,
    );
}

#[test]
fn test_if_accepts_block_operators_in_its_condition() {
    assert_returned("if 2 { fn(a, b) { a < b } } 3 { 42 } else { 0 }", 42);
}

#[test]
fn test_deeply_nested_if_expressions() {
    let source = format!(
        "{}42{}",
        "if true { ".repeat(20),
        " } else { 0 }".repeat(20)
    );
    assert_returned(&source, 42);
}

#[test]
fn test_if_rejects_a_non_boolean_condition() {
    assert_error(
        "if 1 + 2 { missing_true } else { missing_false }",
        "Expected a boolean condition, but got 3",
    );
}

#[test]
fn test_call_creates_a_struct_without_evaluating_its_body() {
    assert_returned("let f = fn() { missing }; case f() { f() => 42 }", 42);
}

#[test]
fn test_braced_fn_leaves_parenthesized_let_continuation() {
    assert_returned("let opl 1 sub = fn(a, b) { a - b };\n(10 sub 3) sub 2", 5);
    assert_returned("let double = fn(n) { n * 2 };\n(double)(21).", 42);
}

#[test]
fn test_let_separator_allows_infix_initializer_and_parenthesized_continuation() {
    assert_returned("let answer = 20 + 22;(answer)", 42);
    assert_returned("let x = let y = 40; y + 2; x", 42);
    assert!(parse_expr("let answer = { 42 } answer").is_err());
}

#[test]
fn test_let_bind_separator_allows_infix_action() {
    assert_returned(
        "let Identity = fn(value) { let bind = fn(next) next(value).; };
         let combine = fn(a, b) Identity(a + b);
         let x <- 20 combine 22; (x)",
        42,
    );
    assert!(parse_expr("let x <- { action } x").is_err());
}

#[test]
fn test_semicolon_discards_bind_result() {
    assert_returned(
        "let Pass = fn(value) { let bind = fn(next) next(value).; };
         let Skip = fn(value) { let bind = fn(_) value; };
         let combine = fn(a, b) Pass(a + b);
         let result = (20 combine 22; let x <- Pass(40); Pass(0); Skip(x + 2); missing);
         result",
        42,
    );
    assert_error("1; 42", "Primitive type `int` has no field `bind`");
    assert!(parse_expr("action;").is_err());
}

#[test]
fn test_calls_in_and_on_braced_functions() {
    assert_returned("(fn(x) { x * 2 })(21).", 42);
    assert_returned("(fn(f) { f(21). })(fn(x) { x * 2 }).", 42);
    assert_returned("(fn(f) ({ f })(21).)(fn(x) { x * 2 }).", 42);
}

#[test]
fn test_call_accepts_let_expressions_as_arguments() {
    assert_returned(
        "let n = 2;
         let sum = fn(a, b, c) { a + b + c };
         sum(let (x, y) = (10, 20); x + y, let n = 10; n, n,).",
        42,
    );
}

#[test]
fn test_call_accepts_a_recursive_let_group_as_an_argument() {
    assert_returned(
        "let sum = fn(a, b) { a + b };
         sum(let { first = fn() { second(). }; second = fn() 40 } first()., 2).",
        42,
    );
}

#[test]
fn test_later_arguments_still_use_caller_scope() {
    assert_returned("let f = fn(x, y) y; let x = 99; f(20, x).", 99);
    assert_error("let f = fn(x, y) y; f(20, x).", "Variable `x` not found");
}

#[test]
fn test_dot_evaluates_a_struct() {
    assert_returned("let f = fn() { 42 }; let value = f(); value.", 42);
    assert_returned("let f = fn(x) { fn() { x } }; f(42).().", 42);
}

#[test]
fn test_field_access_reads_parameters_and_body_bindings() {
    assert_returned(
        "let n = 5;
         let Box = fn(value) unit;
         let f = fn(Box((y, z))) {
             let a = (n + y);
             let (b, c) = (20, 6);
             missing_result
         };
         let s = f(Box((6, 1)));
         s.a + s.y + s.b + s.c - s.z",
        42,
    );
    assert_returned(
        "let f = fn() {
              let (identity,) = (fn(x) x,);
         };
          f().identity(42).",
        42,
    );
}

#[test]
fn test_field_access_can_return_recursive_closures_and_unforced_structs() {
    assert_returned(
        "let f = fn(n) {
             let { first = fn() { second(). }; second = fn() n }
             missing_result
         };
         f(42).first().",
        42,
    );
    assert_returned(
        "let Box = fn(value) missing_result;
         let f = fn() { let box = Box(42); };
         f().box.value",
        42,
    );
}

#[test]
fn test_field_access_uses_the_latest_local_binding() {
    assert_returned("let f = fn(x, x) x; f(1, 42).x", 42);
    assert_returned(
        "let x = 1;
         let f = fn(x) {
             let { x = fn() 0 }
             let x = 42;
             { let x = 99; x }
         };
         f(2).x",
        42,
    );
    assert_returned("let f = fn(x) { let { x = fn() 42 } }; f(0).x().", 42);
}

#[test]
fn test_field_access_excludes_captures_and_nested_bindings() {
    for (source, field) in [
        ("let n = 42; let f = fn() n; f().n", "n"),
        ("let f = fn() f; f().f", "f"),
        ("let { f = fn() g; g = fn() 42 } f().g", "g"),
        ("let f = fn() { { let n = 42; n } }; f().n", "n"),
        ("let f = fn() ({ let n = 42; n }); f().n", "n"),
        ("let f = fn() { let x = { let n = 42; n }; x }; f().n", "n"),
        (
            "let f = fn() { if true { let n = 42; n } else { 0 } }; f().n",
            "n",
        ),
        ("let f = fn(y) { case y { 1 => 0, z => z } }; f(2).z", "z"),
        (
            "let f = fn() { case 1 { z => { let n = z; n } } }; f().n",
            "n",
        ),
    ] {
        assert_error(source, &format!("Struct `f` has no field `{field}`"));
    }
    assert_returned("let f = fn() { { let n = 42; n } }; f().", 42);
    assert_returned(
        "let f = (fn(n) { case n { 0 => 42, _ => f(0). } }); f(1).",
        42,
    );
}

#[test]
fn test_field_access_stops_before_a_let_bind() {
    assert_returned(
        "let f = fn(y) {
             let a = (y + 1);
             let x <- missing_action;
             let a = x;
             a
         };
         f(41).a",
        42,
    );
    let source = "let Identity = fn(value) { let bind = fn(next) next(value).; };
                  let f = fn() { let x <- Identity(42); let after = x; after };";
    for field in ["x", "after"] {
        assert_error(
            &format!("{source} f().{field}"),
            &format!("Struct `f` has no field `{field}`"),
        );
    }
    assert_returned(&format!("{source} f()."), 42);
}

#[test]
fn test_field_access_reports_initializer_errors_but_skips_the_result() {
    let source = "let f = fn(x) { let a = x + 1; missing_result };";
    assert_returned(&format!("{source} f(41).a"), 42);
    assert_error(
        &format!("{source} f(41)."),
        "Variable `missing_result` not found",
    );
    assert_error(
        "let f = fn(x) { let a = missing_initializer; x }; f(42).x",
        "Variable `missing_initializer` not found",
    );
}

#[test]
fn test_structs_cannot_be_called() {
    for source in [
        "let f = fn() { 42 }; f()()",
        "let f = fn(x) { x }; let value = f(42); value()",
        "let f = fn() { missing_body }; let value = f(); value(missing_arg)",
    ] {
        assert_error(source, "Use `.` to evaluate it");
    }
}

#[test]
fn test_dot_does_not_force_a_function_definition() {
    for source in ["let f = fn() { 42 }; f.", "let f = fn() 42; f.x", "Int."] {
        assert_error(source, "Expected a struct");
    }
}

#[test]
fn test_forcing_primitive_instances_returns_unit() {
    for source in [
        "Int().",
        "(42).",
        "0u.",
        "Float().",
        "false.",
        "'x'.",
        "unit.",
        "let Integer = Int; let x = Integer(); x.",
    ] {
        assert_eq!(eval(source).unwrap(), Value::Prim(Prim::Unit), "{source}");
    }
}

#[test]
fn test_repeated_parameter_names_preserve_positional_args() {
    assert_returned(
        "let pair = fn(x, x) { x };
         let value = pair(20, 22);
         case value { pair(first, 22) => { first + value. } }",
        42,
    );
}

#[test]
fn test_function_alias_does_not_shadow_captured_binding() {
    assert_returned(
        "let helper = 42;
         let f = fn() { helper };
         let helper = f;
         helper().",
        42,
    );
}

#[test]
fn test_naming_returned_closure_does_not_introduce_recursive_binding() {
    assert_returned(
        "let f = 42;
         let make = fn() { fn() { f } };
         let f = make().;
         f().",
        42,
    );
}

#[test]
fn test_recursive_calls_keep_definition_struct_name_through_alias() {
    assert_returned(
        "let f = fn(n) { f(42) };
         let alias = f;
         let value = alias(0);
         case value { alias(0) => { case value. { f(n) => n } } }",
        42,
    );
}
