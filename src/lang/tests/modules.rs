use super::*;

#[test]
fn module_identity_is_per_evaluation_and_companions_are_shared() {
    assert_returned(
        "let make = fn() mod { let answer = 42; };
         let A = fn(x) A.shared;
         let A = mod { let shared = make().; };
         let first = A(1).;
         let other = make().;
         case A(2). { mod other => 0, mod first => first.answer }",
        42,
    );
}

#[test]
fn member_patterns_distinguish_modules_structs_and_functions() {
    assert_returned(
        "let M = mod { let x = 40; };
         let A = fn(x) { let y = x; };
         let A = mod { let x = 0; };
         case (M, A, A(2), fn() unit) {
            (_(..) { .. }, _, _, _) | (fn(..), _, _, _) => 0,
            (_, mod { .. }, _, _) | (_, _, mod { .. }, _) | (_, _, _, _ { .. }) => 0,
            (mod { x }, _ { x = 0 }, _(2) { y, .. }, fn()) => x + y
         }",
        42,
    );
    assert_returned("let M = mod { let x = 42; }; case M { _ { x } => x }", 42);
}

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
    assert_error(
        &format!("{bindings} A(0).new"),
        "Struct `A` has no field `new`",
    );
    let source = format!("{bindings} let Alias = A; Alias.field");
    let error = assert_error(&source, "Module `A` has no field `field`");
    let module_start = source.find("A = mod").unwrap();
    assert_eq!(
        error.related_labels[0].span.into_range(),
        module_start..module_start + 1
    );
    assert_error(
        "let A = fn(x) x; let A = mod { let bad = x; }; A.bad",
        "not found",
    );
    assert_error(
        "let A = fn(x) x; let old = A; let A = mod {}; A(42)",
        "Expected a function, but got module `A`",
    );
    let source = "let ABC = mod {}; let alias = ABC; alias.missing";
    let error = assert_error(source, "Module `ABC` has no field `missing`");
    assert_eq!(&source[error.primary_span.into_range()], "missing");
    let definition = &error.related_labels[0];
    assert_eq!(definition.span.into_range(), 4..7);
    assert_eq!(definition.text, "Module defined here");
}
