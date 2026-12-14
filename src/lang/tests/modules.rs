use super::*;

#[test]
fn adjacent_and_recursive_companions_share_the_constructor() {
    for bindings in [
        "let A = fn(x) x; let A = mod { let new = fn() A(42); };",
        "let A = mod { let new = fn() A(42); }; let A = fn(x) x;",
        "let { A = fn(x) x; answer = fn() 42; A = mod { let new = fn() A(answer().); } }",
    ] {
        assert_returned(&format!("{bindings} let B = A; B.new().."), 42);
    }
}

#[test]
fn modules_are_lazy_and_keep_member_scopes_separate() {
    assert_returned("let A = mod { let bad = missing; }; 42", 42);
    assert_returned("mod { let x = 42; }.x", 42);
    assert_returned(
        "let { M = mod { let x = N.y; }; N = mod { let y = 42; } } M.x",
        42,
    );
    assert!(parse_expr("mod { (fn() unit)(). }").is_err());
    let bindings = "let A = fn(x) { let field = x; }; let A = mod { let new = 42; };";
    assert_error(&format!("{bindings} A(0).new"), "no field");
    assert_error(&format!("{bindings} A.field"), "no field");
    assert_error(
        "let A = fn(x) x; let A = mod { let bad = x; }; A.bad",
        "not found",
    );
    assert_error(
        "let A = fn(x) x; let old = A; let A = mod {}; A(42)",
        "Expected a function",
    );
}
