mod common;

use common::{SourceFile, assert_failure, assert_success};

#[test]
fn random_actions_respect_bounds_and_empty_choices() {
    let file = SourceFile::new(
        "import std.rng
         import std.io.Io
         let unused = rng.range(0, 0).;
         let n <- rng.range(-3, -2).;
         let u <- rng.range(9u, 10u).;
         let x <- rng.float().;
         let Bool() <- rng.bool().;
         let never <- rng.chance(0.0).;
         let always <- rng.chance(1.0).;
         let empty <- rng.choose([]).;
         let one <- rng.choose([42]).;
         Io.println(n == -3 && u == 9u && x >= 0.0 && x < 1.0
                    && never == false && always && empty.is_none(). && one.unwrap(). == 42).",
    );
    assert_success(&file.run(), "true\n", "");
}

#[test]
fn invalid_random_actions_report_errors() {
    for (action, message) in [
        ("range(2, 2)", "low < high"),
        ("range(0, 1u)", "same type"),
        ("chance(1.1)", "probability between 0 and 1"),
    ] {
        let file = SourceFile::new(format!("import std.rng\nrng.{action}."));
        assert_failure(&file.run(), message);
    }
}
