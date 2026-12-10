mod common;

use common::{SourceFile, assert_exit, assert_failure};

#[test]
fn arrays_share_constructor_identity_and_preserve_tags_and_old_versions() {
    let source = SourceFile::new(
        "
        import std.array.{ Array, new }
        import std.opt.{ Option, Some, None }

        let Integer = #{Int()};
        let AlsoInteger = #(n) n @ Int();
        let empty = new(Integer).;
        let first = empty.append(1).;
        let two = first.append(2).;
        let branch = first.append(42).;
        let (last, rest) = two.pop().;
        let (only, exhausted) = rest.pop().;
        let (absent, still_empty) = exhausted.pop().;
        let (other, _) = branch.pop().;

        case (array.new(Integer)., empty, rest, still_empty, last, only, absent, other) {
            (Array(#Integer), Array(#Integer), Array(#AlsoInteger), Array(#Integer),
             Option(Some(2)), Option(Some(1)), Option(None()), Option(Some(42))) =>
                case (empty.len()., first.len()., two.len()., rest.len()., still_empty.len().) {
                    (0u, 1u, 2u, 1u, 0u) => 42
                }
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn arrays_accept_match_only_and_zero_hole_tags_and_store_unit() {
    let source = SourceFile::new(
        "
        import std
        import std.opt.{ Option, Some }

        let MatchPair = #(first, last) (first, _, last) if { first < last };
        let OnlyUnit = #() unit;
        let pairs = std.array.Array(MatchPair).append((1, true, 5)).;
        let units = array.Array(OnlyUnit).append(unit).;
        let (pair, _) = pairs.pop().;
        let (popped, _) = units.pop().;
        case (pair, popped) {
            (Option(Some((1, true, 5))), Option(Some(unit))) => 42
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn arrays_accept_primitive_constructor_tags() {
    let source = SourceFile::new(
        "
        import std.array.Array

        let empty = Array(Int);
        let numbers = array.new(Int)..append(42).;
        let (last, rest) = numbers.pop().;
        case (empty, empty.len()., rest.append(last.unwrap().).) {
            (Array(fn Int), 0u, [answer]) => answer
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn rejects_wrong_arity_and_elements_that_fail_the_tag_pattern() {
    for (program, diagnostic) in [
        (
            "array.Array()",
            "Expected 1 arguments for function `Array`, but got 0",
        ),
        (
            "array.new(Int)..append(true)",
            "Pattern value @ T(..) did not match value true",
        ),
        (
            "array.Array(42)",
            "Pattern T @ fn(..) did not match value 42",
        ),
        ("array.new(42)", "Pattern T @ fn(..) did not match value 42"),
        (
            "let Integer = #(n) n @ Int();\narray.Array(Integer).append(true)",
            "Pattern value @ T(..) did not match value true",
        ),
        (
            "let Positive = #(n) n @ Int() if { n > 0 };\narray.Array(Positive).append(0)",
            "Pattern value @ T(..) did not match value 0",
        ),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}

#[test]
fn array_helpers_and_storage_are_private() {
    for (program, diagnostic) in [
        (
            "import std.array.__array_append\nunit",
            "Module does not export `__array_append`",
        ),
        ("Array", "Variable `Array` not found"),
        ("new", "Variable `new` not found"),
        (
            "let Any = #(x) x;\nlet items = array.Array(Any).append(42).;\nitems.__array_data",
            "Struct has no field `__array_data`",
        ),
    ] {
        assert_failure(&SourceFile::new(program).run(), diagnostic);
    }
}

#[test]
fn template_comparison_includes_captured_array_contents() {
    let source = SourceFile::new(
        "
        let Integer = #(x) x @ Int();
        let nonempty = fn(values) { values.len(). > 0u };
        let Tag = fn(values) #(x) x if { nonempty(values). };
        let first = array.Array(Integer).append(1).;
        let same = array.Array(Integer).append(1).;
        let different = array.Array(Integer).append(2).;
        let T = Tag(first).;
        let U = Tag(same).;
        let V = Tag(different).;

        case (U, V) {
            (#T, #T) => 0;
            (#T, _) => 42
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn prints_the_tag_and_elements_in_order() {
    let source = SourceFile::new(
        "
        let Any = #(x) x;
        let items = array.Array(Any).append(42)..append(unit).;
        io.print(items).
        ",
    );
    assert_exit(&source.run(), 0, "Array(#(x) x) [42, unit]\n", "");
}

#[test]
fn literals_use_the_prelude_constructor_and_the_any_value_tag() {
    let source = SourceFile::new(
        "
        import std.array.Array

        let Any = #(value) value @ _;
        let values = {
            let Array = unit;
            let array = unit;
            [true, 40 + 2, unit,].append(false).
        };
        let (last, rest) = values.pop().;
        case (values, rest, last.unwrap().) {
            (Array(#Any), [true, answer, unit], false) => answer
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}

#[test]
fn named_rest_keeps_the_tag_and_methods_of_a_typed_array() {
    let source = SourceFile::new(
        "
        import std.array.Array

        let Positive = #(n) n @ Int() if { n > 0 };
        let values = Array(Positive).append(1)..append(20)..append(22)..append(4).;
        let [1, middle @ .., 4] = values;
        let (last, rest) = middle.pop().;
        case (middle, rest, values.len().) {
            (Array(#Positive), [first], 4u) => { first + last.unwrap(). }
            _ => 0
        }
        ",
    );
    assert_exit(&source.run(), 42, "", "");
}
