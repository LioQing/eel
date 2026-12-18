# Eel language reference

For a first program, start with the [README](./README.md).

- **Running Eel:** [files and the REPL](#files-and-the-repl), [modules and imports](#modules-and-imports).
- **Functions:** [definition and application](#defining-and-calling-functions), [field access](#field-access), [recursive groups](#recursive-let-groups).
- **Values and expressions:** [templates](#templates), [primitive literals](#primitive-literals), [patterns](#structs-and-pattern-matching), [tuples](#tuples), [arrays](#arrays), [strings](#strings), [operators](#operators).
- **Working with actions and results:** [monadic binding](#monad-operations), [optional values and results](#optional-values-and-results), [I/O](#io-actions).

## Files and the REPL

From the repository root, run `cargo run` for the REPL or pass a file path
after `--`, as in `cargo run -- examples/cons.eel`. Pass arguments after
the path, as in `cargo run -- examples/tsv_validator.eel data.tsv`.
Read them with [`Io.args`](#io-actions).

The file runner uses the final value as the exit code. It accepts signed and
unsigned integers from `0` to `255` and treats `unit` as `0`. For any other
value, it reports an error and exits with code `1`. Import `std.io.Io` and use
`Io.println(value).` to print a line and exit with code `0`.

Call `error("message").` to stop evaluation with a runtime error. When running
a file, this reports the message and where the error occurred, then exits with
code `1`. In the REPL, it stops only the current evaluation. The trailing dot
is required: `error("message")` alone creates a struct without raising an error.

For debugging, `inspect(value).` prints the value to standard output in REPL
format, followed by a newline, then returns the same value. For example,
`inspect(40). + 2` prints `40` and evaluates to `42` without an `Io` action.

The REPL prints each expression result and saves it as `it`. A standalone
`let` or `let { ... }` adds immutable bindings without changing `it`.
These standalone declarations can end with or without a semicolon. To
enter an expression or declaration across multiple lines, put `:{` and `:}`
on their own lines around it. Type `:help` for commands or `:quit` (`:q`)
to exit. The REPL also accepts piped input without printing prompts.

## Defining and calling functions

To apply an anonymous function, parenthesize the whole function before the
argument list:

```eel
(fn(n) { n * 2 })(21).
// 42
```

Without the final dot, the application creates a struct without evaluating the
body. To bind the function itself, leave off both the argument list and the dot:

```eel
let double = fn(n) { n * 2 }
```

In the REPL, submit that declaration on its own to save `double` without
changing `it`. In a file, use `let double = fn(n) { n * 2 }; double(21).`.
A `let` expression needs a semicolon after its initializer, even when no
expression follows. If you omit the following expression, the result is
`unit`. The initializer can be an infix expression, as in
`let answer = 20 + 22; (answer,)`.

A braced function body ends at `}`, even if the next expression starts with
`(` on the same line. Put calls that belong to the body inside the braces,
as in `fn(f) { f(21). }`.

### Naming the current struct

Write `fn(parameters) as name` before the body to bind `name` to the struct
created by that call, not to the function itself. The name is local to the
body, and nested functions can capture it. It cannot match a name bound by
a parameter pattern, and it adds neither an argument nor a field.

```eel
let Box = fn(value) as box {
    let get = fn() box.value;
};
Box(42).get().
// 42
```

`as` is a reserved keyword. Patterns also use it to bind a matched value.
During a top-level `let` initializer, the alias exposes parameter fields and
fields from earlier declarations. Selecting any other field or forcing the
same struct with a trailing dot reports an error. A field pattern matches
against the fields initialized so far.

### Templates

Write a template as `#(parameters) pattern`. Parameters are identifiers. Each
must occur exactly once as a hole in the pattern, and each alternative must
expose the same names. Calls fill holes by name. Matching extracts their
values in parameter order, regardless of their order in the pattern.

```eel
let Pair = fn(a, b) unit;
let Swapped = #(x, y) Pair(y, x);
let value = Swapped(2, 40);       // Pair(40, 2)
let Swapped(first, second) = value;
first + second                  // 42
```

Templates are expressions: you can store, pass, return, or call them.
To call an explicit template literal, group the entire literal:
`(#(x) x)(43)` returns `43`. A template with no holes still needs a parameter
list: `#() Pair(1, 2)`. Constructor paths resolve where the template is defined.
A constrained hole such as `#(x) Int() as x` checks its argument when called
and checks the same constraint when matching. The argument supplies the whole
value, so the constraint can be any pattern that binds no names. For example,
`#(x) (1, _, ..) as x` returns its argument unchanged if it is a tuple starting
with `1` and containing at least two elements.

Use `#{pattern}` as shorthand for one constrained hole. For example,
`#{Int()}` works like `#(x) Int() as x`, but does not introduce a name you can
refer to. The pattern must bind no names. The braces also accept alternatives,
as in `#{Int() | Uint()}`. A shorthand literal can be called without grouping:
`#{Int()}(42)` returns `42`.

A template can end with a guard: `let Positive = #(x) Int() as x if x > 0;`.
Braces are optional. An unbraced guard can include calls and infix operators.
To call a guarded literal, group it as in `(#(x) x if x > 0)(42)`.
For the shorthand, a braced guard also marks where the call starts.
The guard can use the holes and names in scope where the template was defined.
When matching, it runs only after the template pattern matches.
A false guard makes the match fail, so a `case` can try the
next arm. When constructing, `Positive(42)` returns `42`, but `Positive(0)`
reports an error. In either use the guard must return a boolean.
Use the explicit form if the guard needs to refer to the hole.

Outside a hole constraint, `_` ignores a value and `..` ignores a run of fields.
Either makes the template **match-only**: `#(x) Pair(_, x)` extracts the second
field, but cannot build a pair. Alternatives, constructor unions, anonymous
constructors, member tests and function signature tests are also match-only
outside constraints. A constraint that binds another
parameter, such as `#(x, y) (y, ..) as x`, is match-only: it extracts both the
whole tuple and its first element. `Swapped(..)` checks the template without extracting
its holes. Member tests on `Swapped` itself are not supported.

Use `#T` in a pattern to match a **template value** by its pattern and guard.
For example, these two tags have the same structure even though only one names
its hole:

```eel
let Box = fn(T, T(..) as value) unit;
let unbox_as = fn(T, Box(#T, value)) value;
let Number = #{Int()};
let Integer = #(n) Int() as n;
unbox_as(Number, Box(Integer, 42)).   // 42
```

Use `#{pattern}` in a pattern to compare against a template without naming it.
The same syntax creates a template in an expression. In both positions, the
pattern inside the braces must bind no names.

```eel
let Pair = fn(T, T(..) as left, T(..) as right) unit;
Pair(#{Pair(#{Int()}, ..)}, Pair(#{Int()}, 1, 2), Pair(#{Int()}, 3, 4))
```

Each inner `Pair` must store a tag structurally equivalent to `#{Int()}`.
Neither `#{Int() | Bool()}` nor `#{1 | 2}` matches that tag, even if the
payloads are `1` and `2`.

Use `#(parameters) pattern` in a pattern to compare against an explicit
template. Its parameters are template holes, not bindings in the
surrounding pattern. For example:

```eel
case #(left, right) (left, right) {
    #(a, b) (a, b) => true,
    _ => false
}
```

Group the whole tag pattern before an outer alternative or alias, as in
`(#(a, b) (a, b)) | #Other` or `(#(x) Int() as x) as tag`. Without the
parentheses, the alternative or alias is part of the template's pattern.
Inline tag patterns compare against unguarded templates. Use `#T` to compare
against a named template with a guard.

`#tags.Number` looks up `tags.Number` the same way as `tags.Number(..)` or
`fn tags.Number`. Qualified references inside a template's pattern or guard
also use ordinary field lookup, which can evaluate field declarations.
The comparison itself does not run the guards or apply the templates.

Hole names can differ, but their parameter positions matter. During comparison,
constructor paths and free names are resolved where each template was defined.
Captured functions match by closure identity, and captured structs match by
constructor and stored arguments. A missing free name reports a lookup error.

Constructor unions compare by resolved constructor and then by payload pattern,
not by variant order. For example, `#{Int() + Bool()}` and `#{Bool() + Int()}`
match the same template tag. Ordered `|` alternatives still compare in order.

Use `#T as tag`, `#{Int()} as tag`, or `#A | #B as tag` to keep the actual
matched value. A bare tag pattern in a template is match-only, since it does
not supply a value to construct.

The [typed list example](examples/typed_list.eel) builds a runtime-checked
collection. `List` wraps an element template and either `Nil()` or a `Cons`
payload. For `Cons`, the `List` constructor uses `T(..)` to check the head and
`#T` to check that the tail carries a matching element template. Standard
arrays do not carry element templates.

#### Standard templates

Import `Integral`, `Number`, and `Text` from `std.templates` to match groups
of standard values:

- `Integral` matches `Int()` or `Uint()`.
- `Number` matches `Integral(..)` or `Float()`.
- `Text` matches `Char()` or `Str()` from `std.str`.

```eel
import std.templates.Integral

let is_integral = fn(value) case value {
    Integral(..) => true,
    _ => false
};
is_integral(42u).   // true
```

Use `Integral(..) as n` to bind the matched value or `Integral(n)` to extract
it from the template's single hole. Calling `Integral(42u)` as an expression
checks the argument and returns it unchanged.

## Primitive literals

Integers are decimal by default. Use `0b` for binary, `0o` for octal, or
`0x` for hexadecimal. For example, `0b101010`, `0o52`, and `0x2A` all equal
`42`. A minus sign goes before the prefix, as in `-0x2A`.

Unsigned integers use a `u` suffix in any base, as in `42u` or `0x2Au`,
and range from `0u` to `18446744073709551615u`.

Characters use single quotes around one Unicode
character, as in `'a'` or `'🦀'`. Character escapes are `\'`, `\\`, `\n`,
`\r`, `\t`, and `\0`. The boolean literals are `true` and `false`.

These literals also work in patterns. A pattern matches the same type and
value, so `42u` does not match `42`.

Use a constructor pattern such as `Int()` to match any value of that primitive
type, or `Int() as x` to also bind the matched value to `x`. The built-in
constructor names are `Unit`, `Float`, `Int`, `Uint`, `Char`, and `Bool`. They
can be aliased or shadowed like other constructor names. Types match exactly:
`Int()` does not match `42u` or `42.0`. The `Unit()` pattern matches the same
value as the `unit` and `()` literals.

In an expression, calling one of these constructors takes no arguments and
returns its default value: `unit`, `0.0`, `0`, `0u`, `'\0'`, or `false`,
respectively. A trailing dot evaluates the body and returns `unit`, whether
the value came from a constructor call (`Int().`) or a literal (`(42).`).

```eel
case 42u {
    Uint() as x => x,
    _ => unit
}
// 42u
```

Primitive methods use the same application rules as other functions. Selecting
a method the receiver type does not provide is a field error. Typed parameters
reject mismatches at application (`1.div(false)` or `1.cmp(2u)`). Methods
derived by `cmp_methods` check types when they run the comparison, so
`1.min(2u)` creates a pending call and `1.min(2u).` raises an error.

Member patterns can bind the same methods as field selection. Primitives have
no positional fields, and their backing values are not exposed as members.

```eel
let Int() { add, .. } = 42;
add(1).
// 43
```

### Primitive conversions

Numbers and characters have four built-in conversion methods:

```eel
1.to_float().  // 1 as a float
2u.to_int().   // 2
3.to_uint().   // 3u
65.to_char().  // 'A'
```

Like other functions, these methods need a trailing dot to evaluate the result.
To chain conversions, group the evaluated result: `(65.to_char().).to_uint().`.
Floats are truncated toward zero when converting to integers or characters.
Converting integers to floats can round large values. Characters convert
through their Unicode code points. Non-finite floats cannot convert to
integers or characters, and out-of-range values and invalid Unicode code
points raise runtime errors. Conversion errors show the evaluated input
value, its type, the target type, and the reason for failure. `bool` and
`unit` do not support these four conversions.

Every primitive has `to_str().`, which returns a `Str` for display. It uses
plain decimal digits for `uint` (no `u` suffix) and gives the character
itself for `char`, without quotes or escapes.

### Numeric methods

- `int.abs().` returns the absolute value and raises an error if the result
  would overflow. `int.signum().` returns `-1`, `0`, or `1`.
  `int.rem_euclid(divisor).` returns a nonnegative remainder, even for a
  negative dividend or divisor. Like `%`, it raises an error for a zero
  divisor or when the minimum `int` is divided by `-1`.
- `checked_add(other).`, `checked_sub(other).`, `checked_mul(other).`, and
  `checked_div(other).` take two `int` values or two `uint` values. They return
  `Option(Some(result))` on success and `Option(None())` on overflow,
  unsigned underflow, or division by zero.
- Integers also provide `saturating_add`, `saturating_sub`, `saturating_mul`,
  `wrapping_add`, `wrapping_sub` and `wrapping_mul`. The saturating methods
  stop at the type's limits. The wrapping methods keep the low 64 bits.
- `pow(n).` takes a nonnegative integer exponent. `checked_pow(n).` returns
  `None` on overflow. `mod_pow(n, modulus).` uses a positive modulus of the
  receiver's type and avoids overflow in intermediate products.
- `gcd(other).` and `lcm(other).` return a nonnegative result of the input
  type or raise an error on overflow. `abs_diff(other).` returns a `uint`.
  `div_ceil` rounds toward positive infinity. `div_euclid` pairs with
  `rem_euclid`. `is_multiple_of(0).` is true only for zero.
- `isqrt().` rounds down. `ilog(base).`, `ilog2().` and `ilog10().` return
  the floor of the logarithm as a `uint` for positive inputs and bases
  greater than one. Unsigned integers have `is_power_of_two` and
  `next_power_of_two`. Signed integers have `is_positive`, `is_negative`,
  `checked_abs` and `unsigned_abs`.
- `count_ones`, `count_zeros`, `leading_ones`, `leading_zeros`,
  `trailing_ones` and `trailing_zeros` count bits in a 64-bit representation
  and return a `uint`. `reverse_bits()`, `rotate_left(n)` and
  `rotate_right(n)` preserve the integer type.
- Floats provide `abs().`, `floor().`, `ceil().`, `round().`, and `sqrt().`.
  `round` rounds halfway values away from zero, and `sqrt` returns NaN for
  negative inputs. `is_finite().` distinguishes finite values from infinities
  and NaN, and `is_nan().` tests specifically for NaN. `signum().` returns
  `1.0` for positive values and `+0.0`, `-1.0` for negative values and `-0.0`,
  and NaN for NaN.
- `min(other).`, `max(other).`, and `clamp(min, max).` work on all primitive
  types. All operands in a call must have the same type. Float `min`
  and `max` return the non-NaN operand if exactly one is NaN, and NaN if
  both are NaN. `clamp` raises an error for reversed bounds or NaN bounds.
  With valid bounds, a NaN receiver stays NaN.

### Character methods

`is_whitespace().` and `is_alphabetic().` use Unicode properties.
`is_ascii_digit().` recognizes only `'0'` through `'9'`.
`to_digit(radix).` accepts an `int` or `uint` radix between `2` and `36`
inclusive. It recognizes ASCII digits and letters without regard to case
and returns an `Option` containing a `uint` if the character is a valid
digit in that radix. An out-of-range radix raises an error.
`Char.from_digit(n, radix).` returns the corresponding lowercase digit as an
option. `is_numeric`, `is_alphanumeric`, `is_lowercase` and `is_uppercase`
use Unicode properties. For ASCII, use `is_ascii`, `is_ascii_alphabetic`,
`is_ascii_alphanumeric`, `is_ascii_lowercase`, `is_ascii_uppercase`,
`is_ascii_whitespace`, `is_ascii_hexdigit`, `to_ascii_lowercase` and
`to_ascii_uppercase`.

```eel
'F'.to_digit(16)..unwrap().     // 15u
42u.to_str()..concat(" kg").   // "42 kg"
```

## Structs and pattern matching

Eel evaluates the arguments when you apply a function, then stores their
values in the struct. A `case` pattern like `cons(x, xs)` looks up `cons` in
the scope of the `case` and matches structs made by that function definition.
The constructor can also be a dotted field path, as in `list.cons(x, xs)`.
An alias matches too, but a new definition with the same name does not.
The pattern unpacks the arguments without evaluating the body. That's how the same `fn`
declaration can work as a function or as a data constructor.

```text
let cons = fn(x, xs) unit;
let nil = fn() unit;

let length = fn(xs) {
    case (xs) {
        nil() => 0,
        cons(_, tail) => { 1 + length(tail). }
    }
};

length(cons(1, cons(2, nil()))).
// 2
```

Here `cons` and `nil` are list constructors. Their bodies return `unit`,
but the list code never evaluates them. The full
[list example](examples/cons.eel) also defines `map`, which takes a function
as an argument and uses `f(x).` to compute each new element.

### Pattern forms

- `_` matches any value without binding a name. `_name` is a normal binding.
- `..` skips zero or more fields in an array, tuple, struct, or function
  signature pattern. It can appear once per list, at either end or in the
  middle: `(first, .., last)` requires at least two elements. In an array
  pattern, `.. as rest` binds the skipped elements as an array.
- `A { x, y = p }` binds `x` and matches `p` against `y`, using the same
  fields as `.x` and `.y`. Without `..`, the list must cover every visible
  field. End it with `..` to ignore other fields. You can also match arguments
  and members together (`A(first, ..) { x, .. }`), or omit the constructor
  name (`_ { x, .. }` or `_(..) { x, .. }`). `_ { x, .. }` also matches
  associated fields on constructors, including primitive constructors such as
  `Int`. `mod { x, .. }` matches only modules.
- `_(..)` matches any struct or primitive without naming a constructor or
  evaluating a body. It does not match functions or nonempty tuples. A wildcard
  constructor takes the same argument patterns as a named one: `_(A(x), ..)`
  matches `A(x)` against the first argument and ignores the rest. `_(x)` matches
  a struct with exactly one argument. Use `_(..) as value` to bind the whole value.
- `fn Name` matches the constructor itself by identity, so aliases match too.
  The name can be a path, such as `fn str.Str` or `fn ns.inner.Tag`, using
  the same field lookup as a struct pattern.
  For example, `fn Int` matches `Int`, while `Int()` matches integers. In a
  template, `fn Name` binds no hole and supplies the constructor from the
  template's definition scope when building a value.
- `fn(_)` matches a function with exactly one parameter; `fn(_, _)` requires
  two. `fn(List(_))` inspects the declared parameter pattern, so a function
  declared as `fn(x) x` does not match it. Use `fn(_) as f` to bind the matched
  function to `f`. A named constructor in a signature pattern cannot match a
  constructor supplied by an earlier parameter, whose value is not yet known.
  Primitive constructors such as `Int` have an empty signature, so `fn()` and
  `fn(..)` match them.
- `fn(..) { .. }` requires an associated module, even if it is empty.
  Without the braces, `fn(..)` matches functions with or without one.
  Use `fn(_) { new, .. }` to bind `new` from a one-parameter function's
  associated module. Primitive constructors also have associated modules,
  so `fn() { from_str, .. }` matches `Int` and binds `Int.from_str`.
- `p | q` tries the alternatives from left to right. Every alternative must
  bind the same names the same number of times, with the same operator
  annotations. The names can appear in different positions.
- `A(...) + B(...)` is an unordered constructor union. Every branch must name
  a single outer constructor and follow the same binding rules as `|`.
  When the union is tried, constructor names are resolved in the pattern's
  scope. Two branches with the same constructor, even through aliases, are an
  error. Only the payload pattern for the value's constructor is tried. If it
  fails or no branch has that constructor, the union does not match.
  Use `|` inside a payload for ordered alternatives, as in `A(0 | 1) + B(_)`.
- `p as name` binds the entire matched value to `name`, in addition to any
  names bound by `p`. Write `p | q as name` or `A() + B() as name` to
  capture the whole value whichever branch matched. To put an alias inside a
  branch, group it: `(0 as n) | (1 as n)`. Use `p as x as y` to bind the
  same value to both names.

```eel
case (1, 42) {
    (0, n) | (1, n) as whole => (whole, n),
    _ => unit
}
// ((1, 42), 42)
```

These patterns also work in `let`, function parameters, and `let ... <- ...`.
In function signature tests, a `+` pattern checks a declared union with the
same constructors in any order and matches their payload patterns.

Only standalone `|` and `+` tokens between patterns separate alternatives
and union branches. `+` binds more tightly than `|`, and `as` binds less
tightly than both. In expressions, `|` is still bitwise OR and `+` is still
addition. `or` and `@` are ordinary identifiers, and `@` can also appear in
longer names such as `a@b`. `#` is reserved for template expressions and
tag patterns.

### Pattern guards

A `case` arm can put an `if` guard between its pattern and `=>`:

```eel
let Arg = fn(n) unit;
let Struct = fn(arg, extra) unit;

case Struct(Arg(100), unit) {
    Struct(Arg(n), ..) if n == 100 => n,
    _ => 0
}
// 100
```

The guard runs only after the pattern matches and can use the names it
binds. It must return a boolean. If it returns `false`, `case` moves on to
the next arm. For a pattern with alternatives, the first matching alternative
supplies the bindings for the guard.

In a `case` arm, `=>` introduces the body. It can still be bound and used as
an operator in expressions. Parenthesize infix uses of `=>` in guards and arm
bodies to distinguish them from the start of an arm.

Separate arms with `,`. The comma is optional after a block body
(`{ ... }`) and before the closing `}` of the case.

### Field access

`f(x).name` evaluates the `let` and `let { ... }` declarations at the top
level of the function body, then returns the latest local binding named
`name`. This includes names introduced by parameter and `let` patterns.
The final expression is skipped, and field access stops before the first
`let ... <- ...` without running it. Errors in the `let` initializers that
do run are still reported.

```eel
let make = fn(x) {
    let double = (x * 2);
};
make(21).double
// 42
```

Captured names and bindings inside nested blocks, `if` branches, or `case`
arms aren't fields. A missing name is a runtime error. A field that holds a
struct or function returns that value without forcing it, so accesses and
calls can be chained. The field name must immediately follow the dot, so
`f(x). + 1` still adds `1` to the result of `f(x).`.

## Modules and imports

Prefer importing standard-library constructors directly. For example,
`import std.io.Io` lets you write `Io.println(42).` without naming the module
at each call. Import any variant constructors you need for patterns separately
or in the same group.

Files, user modules, and the REPL start with `$` from `std.fmt` and the
[standard infix operators](#operators) from `std.ops`. These are the only
names the prelude adds. Import library namespaces and other symbols
explicitly, including `std.ops.not` and `std.ops.complement`. You can also
use `import std` to access the library through that namespace.

String, tuple, and array literals and literal patterns work without
imports. Import their constructors to use them by name.

Put `import` declarations at the top of the file, before any bindings or
expressions. Each import may end with a semicolon. Import one symbol with
`import std.io.Io`, or several with
`import std.io.{ Io, stdout }`. These bind the selected names directly and
preserve any `opl` or `opr` declarations. In the REPL, put imports at the
start of a submission or enter them on their own.

```eel
import std.io.Io;

let x <- Io.return(42).;
Io.println(x).
```

Only top-level `let` bindings are exported as symbols, including names
bound by patterns and recursive `let` groups. Imported symbols aren't
automatically re-exported. If `m` defines `let io_print = Io.print(1).`,
use `import m.io_print` and then call `io_print.bind(...)` in your code.
`import m.io_print.bind` is not an import path.

Import the module namespace when you want to qualify names. For example,
`import std.io as console` lets you write `console.Io.println(42).`. Inside an
import group, `.` imports the namespace under the last name in the path.
For example, `import std.io.{ ., Io }` binds both `io` and `Io`. Use `as` to
rename either kind of group member:

```eel
import std.io.{ . as console, Io as Action }
```

An aliased symbol keeps its original fixity under the new name. Groups can
nest to import from multiple modules in one declaration:

```eel
import std.{ io.{ ., Io }, opt.{ Option, Some } }
```

This binds `io`, `Io`, `Option`, and `Some`. A nested group follows an exposed
submodule path relative to its enclosing group. It only binds the namespace
if you include `.` in that group.

A module can expose a submodule by importing its namespace, using the alias
if given.
For example, `collections/mod.eel` can expose `collections/list.eel`:

```eel
import list
```

A neighboring file can then write:

```eel
import collections.list.{ cons, nil, length }

let xs = cons(1, cons(2, nil()));
length(xs).
// 2
```

Module names are unquoted and omit the `.eel` extension. The first name is
resolved relative to the file containing `import`, or to the working directory
in the REPL. `import list` looks for `list.eel` or `list/mod.eel`; it is
ambiguous if both exist. Dotted import paths only follow exposed submodule
namespaces. `std` is reserved for the bundled standard library.

Imports are resolved before the importing file runs. A module sees its own
imports, built-ins, and prelude, not the caller's bindings. Explicit imports
and local bindings can shadow the prelude, and prelude bindings are not
automatically re-exported. An imported file's final expression must be `unit`
if present. It can be omitted after a `let` binding or recursive `let` group,
or when the file contains only imports. A module namespace cannot be called
or forced with a trailing dot.

Each file is loaded once per run or REPL session, so constructors match
across imports. Explicit imports of literal constructors use the same
definitions as literal syntax. Namespace and named imports can form cycles.
Import paths and names are checked up front, but a module's own imports are
resolved to values only when used. This lets functions in different modules
call each other. Direct named imports in the entry file or REPL still load
their values up front. If a top-level initializer tries to read a value
from a module whose declarations are still being initialized, evaluation
reports a circular initialization error.

Try `cargo run -- examples/imports/main.eel` for a runnable example.

An inline `mod` with the same name as a constructor in a recursive `let`
group provides associated fields. Access those fields on the constructor,
not on an instance. For example:

```eel
let {
    Counter = fn(n) { let value = n; };
    Counter = mod { let new = fn() Counter(0); }
}
Counter.new()..value
// 0
```

Standard-library factories use associated fields. Import the constructor
and use `Io.print`, for example, rather than importing the field directly.

## Tuples

Tuples are positional values. `(x, y)` is a pair, `(x,)` is a one-element
tuple, `(x)` just groups `x`, and `()` is another spelling of `unit`. A
trailing comma is allowed. `f(x, y)` passes two arguments, while `f((x, y))`
passes one tuple. Tuple elements are evaluated left to right, but a struct
stored in a tuple is not forced.

Tuple literals construct `std.tuple.Tuple` values. Import `std.tuple.Tuple`
to match the constructor with `Tuple() as t`. Calling `Tuple()` directly
constructs an empty tuple, distinct from `unit`.

`t.get(n).` takes a zero-based `int` or `uint` index and returns
`Option(Some(item))` if present, or `Option(None())` if out of bounds.
It does not force the item.

```eel
import std.tuple.Tuple

let Tuple() as t = (20, 22);
t.get(1)..unwrap().
// 22
```

```text
let point = (20, (22,));
case point {
    (x, (y,)) => { x + y }
    _ => 0
}
// 42
```

Tuple patterns match by position and, unless they contain `..`, require the same number of elements.
You can use any `case` pattern on the left of `let`, including in standalone
REPL declarations:

```text
let (x, (y,)) = (20, (22,));
x + y
// 42
```

If the value doesn't match, Eel reports a runtime error at the pattern.
None of the names or operator declarations from a failed match take effect.

Function parameters use the same patterns. `fn((x, y)) { x + y }` takes one
pair, while `fn(x, y) { x + y }` takes two arguments. Arguments must match
when the function is applied, even if you never force its body with `.`.
The resulting struct still stores the original arguments by position.

Arguments are evaluated and matched from left to right. Each argument
expression uses the caller's scope. Each parameter pattern uses the function's
definition scope plus bindings from earlier parameters. For example:

```eel
let Point = fn(T, T(..) as x, T(..) as y) unit;
let Box = fn(value) unit;
let p = Point(Box, Box(20), Box(22));
p.x.value + p.y.value
// 42
```

Both `x` and `y` must be values built by the constructor passed as `T`.

## Monad operations

A monadic value is a struct with a unary `bind` field. `action.bind(next).`
gets that field, applies it to the continuation `next`, and evaluates the
call. `let x <- action; rest` is shorthand for `action.bind(fn(x) { rest }).`.

```text
let Identity = fn(value) {
    let bind = fn(next) next(value).;
};

let result = {
    let x <- Identity(41);
    Identity(x + 1)
};
result.value
// 42
```

The action on the right of `<-` can be an infix expression.
The left side can be any pattern, including `(x, y)` or `_`. If `bind`
doesn't call the continuation, the pattern is not matched.

Use `action; rest` as shorthand for `let _ <- action; rest` when
you don't need the bound value. Both forms require a following expression.
To use the shorthand inside a `let` initializer, group it with parentheses
or braces so its semicolon stays inside the initializer.

## Optional values and results

Import `std.opt.{ Option, Some, None }` for values that may be absent.
Construct them with `Option(Some(value))` or `Option(None())`, or use
`Option.some(value).` or `Option.none().`.

Import `std.res.{ Result, Ok, Err }` for computations that can fail with a reason.
Construct them with `Result(Ok(value))` or `Result(Err(reason))`, or use
`Result.ok(value).` or `Result.err(reason).`. Both modules require an explicit
import. Import just `Option` or `Result` if you don't need the variant names.

The wrappers check the variant when constructed, but `Some`, `Ok`, and `Err`
can hold any value. To check a payload when you use it, match it with a pattern
such as `Option(Some(Int() as n))`.

```eel
import std.opt.{ Option, Some, None }

let number = Option.some(21).;
let doubled = number.map(fn(n) { n * 2 }).;
case doubled {
    Option(Some(n)) => n,
    Option(None()) => 0
}
// 42
```

Both wrappers provide `map`, `and_then`, `or_else`, `unwrap`, `unwrap_or`,
and `unwrap_or_else`. `map(f).` transforms a `Some` or `Ok` payload. The result
can be a different kind of value. On `None` or `Err`, it skips `f` and preserves
the variant. `and_then` takes a callback that receives the payload and returns
the same kind of wrapper. `bind` is an alias for `and_then`, so `let ... <- ...`
skips the rest of the expression on `None` or `Err`.

`or_else` runs a fallback that returns a wrapper, while `unwrap_or_else`
runs one that returns a plain value. These callbacks take no arguments for
`Option` and receive the error reason for `Result`. Use `unwrap_or` if you
already have a default value. `unwrap` raises an error on `None` or `Err`.
The message names the variant without printing the `Err` payload.

`Option` also has `is_some`, `is_none`, and `filter`. `Result` also has
`is_ok`, `is_err`, `map_err` to transform an error reason, and `unwrap_err`
to extract the reason or raise an error that names the `Ok` variant.

`option.ok_or(reason).` and `option.ok_or_else(fn() reason).` turn `None`
into `Err`. `result.ok().` and `result.err().` keep just the selected payload
as an `Option`. `flag.then_some(x).` returns `Some(x)` when true and `None`
otherwise. `flag.then(f).` calls `f().` only when true.

- `map_or(default, f).` and `map_or_else(fallback, f).` transform a `Some`
  or `Ok` and otherwise use the same fallback rules as `unwrap_or` and
  `unwrap_or_else`. `expect(message).` and `Result`'s `expect_err(message).`
  supply a custom message on failure.
- `and(other).` returns `other` on success. `or(other).` returns it on
  failure. `flatten().` removes one layer of the same wrapper. `transpose().`
  swaps nested `Option` and `Result` layers. `iter().` yields only a `Some`
  or `Ok` payload.
- `is_some_and`, `is_ok_and` and `is_err_and` test the selected variant and
  its payload. `is_none_or` accepts absence or a matching payload.
- `Option.xor` keeps the only present value. `zip(other).` pairs two present
  values, `zip_with(other, f).` combines them with `f`, and `unzip().`
  turns an optional pair into two options.

Run [the Option example](examples/option.eel) with
`cargo run -- examples/option.eel`, and [the Result example](examples/result.eel)
with `cargo run -- examples/result.eel`.

## Strings

Import `std.str.Str` to use the constructor directly. `Str()` constructs
an empty string. A `Str` is an ordinary Eel
struct backed by a Rust `String`, not a primitive.

Double-quoted literals construct a `Str` directly, without an import.
They accept Unicode text and the escapes `\"`, `\'`, `\\`, `\n`, `\r`, `\t`,
and `\0`.

You can match the imported constructor:

```eel
import std.str.Str

case "Alice" { Str() as a => a.len()., x => x }
// 5u
```

A string literal pattern matches the entire contents exactly:

```eel
case "hi".push_back('!'). {
    "hi!" => 1,
    _ => 0
}
```

String methods operate on Unicode scalar values (`char`), not bytes or
grapheme clusters. `text.len().` returns the count as a `uint`, while
`text.byte_len().` counts UTF-8 bytes.
`text.push_front(c).` and `text.push_back(c).` return new strings with `c`
added at the start or end.

`char_indices().` yields `(index, char)` pairs, and `bytes().` yields UTF-8
bytes as unsigned integers. `iter`, `char_indices`, and `bytes` are
double-ended and exact-sized. Character iterators count the scalar values
once when created. `find` and
`rfind` return an optional character index. `matches` yields non-overlapping
matches as strings and `match_indices` pairs each one with its starting index.
`split_once` and `rsplit_once` return an optional pair without the separator.
`splitn(n, separator).` yields at most `n` parts, keeping the unsplit remainder
in the last part.

`slice(start, end).` excludes `end`. `split_at(i).` returns a prefix and
suffix. `try_slice` and `try_split_at` return `None` on invalid bounds.
`reverse` reverses scalar values. `to_lowercase` and `to_uppercase` use
Unicode mappings. `to_ascii_lowercase`, `to_ascii_uppercase` and
`eq_ignore_ascii_case` leave non-ASCII characters alone. `is_ascii` tests
the entire string.

`text.is_empty().` tests whether the string has no characters.
`text.contains(needle).`, `text.starts_with(prefix).`, and
`text.ends_with(suffix).` accept either a `char` or a `Str` and match exact
contents. An empty string matches in all three methods, even on empty text.
`text.concat(other).` returns a new string with `other` appended.
`text.repeat(n).` returns `n` copies of the whole string in order. It accepts
an `int` or `uint` count and returns `""` for zero or negative counts.
`text + other` calls `add`, an alias for `concat`, and `text * n` calls `mul`,
an alias for `repeat`.

`text.split().` returns an iterator over words separated by Unicode whitespace.
`text.split_with(separator).` splits on a `char` or `Str`, keeping empty
fields. An empty separator yields each character as a string, with an empty
string at each end. `text.lines().` returns a lazy iterator over lines, removing
`\n` and `\r\n` endings but leaving lone `\r` characters intact. Blank lines are
kept, but a final line ending adds no extra item, and empty text yields no lines.
`split`, `split_with`, `lines`, `matches`, and `match_indices` support pulls
from either end. Reverse pulls preserve the matches chosen from the left,
even when occurrences overlap. For example, `"aaa".split_with("aa").`
yields `""` then `"a"`, so its first back pull yields `"a"`.
`separator.join(cursor).` combines an iterator of strings, putting `separator`
between consecutive items.

```eel
" / ".join("  one   two ".split().).
// "one / two"
```

`trim`, `trim_start`, and `trim_end` remove whitespace from both ends, the
start, or the end. `trim_with`, `trim_start_with`, and `trim_end_with` take
a `char` or `Str` and remove repeated matches instead. `trim_prefix` and
`trim_suffix` remove just one match and leave the text alone if it is absent.

`text.replace(from, to).` replaces all non-overlapping matches from left to
right. `replace_first` and `replace_last` replace only the first or last
match. Both arguments must be characters or both must be strings.

`text.split_first().` returns `Option(Some((first, rest)))`, and
`text.split_last().` returns `Option(Some((rest, last)))`. Both return
`Option(None())` on empty strings. `text.first().` and `text.last().` return
the corresponding character as an `Option`. `text.get(n).` takes a zero-based
`int` or `uint` index and returns `Option(None())` if out of bounds.

`text.take(n).` returns the first `n` characters, and `text.drop(n).` returns
everything after them. Both accept `int` or `uint` counts and clamp them to
the range from zero to the string length. None of these methods changes `text`.

`text.iter().` returns a lazy iterator over the string's characters in order.
No import is needed to call `text.iter().`.
`Str.from_iter(cursor).` and `cursor.collect(Str).` build a string from the
cursor's `char` values in order. An empty cursor produces `""`; a non-`char`
item raises an error.

Use `Str.try_from_iter(cursor).` or `cursor.try_collect(Str).` for input that
may contain other values. They return `Result.ok(text).` on success, or
`Result.err("Expected a char from the iterator").` at the first non-`char` item,
without pulling the rest. Runtime errors from the cursor still propagate.

```eel
import std.str.Str

let text = Str().push_back('🦀').;
let (rest, last) = text.split_last()..unwrap().;
{ (last, text.len()., rest.len().) }
// ('🦀', 1u, 0u)
```

### Parsing and formatting

`text.parse(target).` calls `target.from_str(text).`, and
`text.try_parse(target).` calls `target.try_from_str(text).`. You can supply a
constructor or module with the corresponding function.

All six primitive constructors support both functions. `from_str` raises an
error on invalid input. `try_from_str` returns a `Result` containing the
parsed value or a string describing the error. Parsing uses the whole string.
Use `trim` first to ignore surrounding whitespace. `Unit` accepts `"unit"`,
`Bool` accepts `"true"` or `"false"`, and `Char` requires one Unicode scalar.
Integers are decimal, without a `u` suffix.

```eel
let count = " 42 ".trim()..parse(Uint).;
let scale = Float.try_from_str("1.5")..unwrap_or(1.0).;
count.to_float(). * scale
// 63
```

### Formatting

Use `$"..."` to insert expressions into a string. Write `{{` and `}}` for
literal braces. Braces in ordinary strings need no escaping.

```eel
let name = "Eel";
$"Hello {name} {{count: {120 + 3, *<#10x}}}"
// "Hello Eel {count: 0x7b******}"
```

Any path immediately followed by a double quote can replace `$`. The
parser turns `custom.show"Hi {name}{n, #x}!"` into this call:

```eel
custom.show(["Hi ", "", "!"].iter()., [(name, ""), (n, "#x")].iter().).
```

The first iterator includes empty strings between adjacent expressions
and at either end. The second pairs each value with the text after the
comma, trimmed on both ends, or `""` if omitted. Custom functions can
interpret that text however they like.

`std.fmt.$` parses each specifier with `FormatOptions.from_str(text).`.
The order is `[[fill]align][sign][#][0][width][.precision][type][?]`. Width
and precision are decimal counts. The type is a style character listed
below. An empty specifier uses the defaults. Invalid specifiers raise an
error. Use `FormatOptions.try_from_str(text).` to get a `Result` instead.

`std.fmt.FormatOptions.new().` returns the default display options. Each
builder method returns a new set of options. In display mode, `options.format(value).` calls
`value.to_formatted_str(options).` and requires a `Str` result. Only
primitives (including `unit`) and strings provide both formatting methods
in the standard library. `to_str().` uses the default options for primitives
and returns the original string for `Str`.

```eel
import std.fmt.{ FormatOptions, format }

let plain = FormatOptions.new().;
let hex = plain.style('X')..alternate(true)..width(6)..zero_pad(true).;
let "0x002A" = hex.format(42).;
let "**abc**" = plain.fill('*')..align('^')..width(7)..format("abc").;
let "\"eel\" 'a' 2.0" = $"{"eel", ?} {'a', ?} {2.0, ?}";

format(["Found ", " at ", "."].iter()., [("src", plain), (42, hex)].iter().).
// "Found src at 0x002A."
```

`format(parts, values).` takes two iterators. Each `(value, options)` pair
fills one gap between consecutive strings in `parts`. Missing or extra
pairs raise an error. Two empty iterators produce `""`.

- `style(c)` selects binary (`'b'`), octal (`'o'`), hexadecimal (`'x'` or
  `'X'`), or exponential notation (`'e'` or `'E'`). The last style wins.
  Exponential notation accepts integers and floats. The other styles require
  integers and display negative values in 64-bit two's complement.
- `width(n)` sets a minimum character count. `fill(c)` sets the padding
  character (default space). `align('<')`, `align('^')`, and `align('>')`
  align left, center, and right. Numbers default to right alignment and text
  to left alignment.
- `sign('+')` shows a plus sign on nonnegative numbers. `sign('-')` restores
  the default. `alternate(true)` adds `0b`, `0o`, or `0x`. `zero_pad(true)`
  pads numbers after the sign and base prefix, overriding fill and alignment.
- `precision(n)` sets the number of digits after the decimal point for
  floats and exponential notation. It limits text to `n` characters and
  has no effect on other integers. Width and precision accept `int` or
  `uint` from 0 through 65535.
- `debug(true)` or a trailing `?` quotes and escapes strings and characters
  as Rust does, ignoring width and precision for those literals. Floats use
  Rust's debug notation (for example, `2.0` instead of `2`) unless an explicit
  precision or exponential style applies. All six styles can precede `?`,
  with the same restrictions on value types as usual.

Debug formatting works on every value. By default it shows array and tuple
elements, collection entries in iteration order, and struct constructor
arguments without initializing fields. It labels functions, modules,
templates and file handles. `#?` indents nested values on separate lines.
Numeric options apply to individual elements.

```eel
let Label = fn(name) unit;
let "[Label(name=\"eel\"), (2.0,)]" = $"{[Label("eel"), (2.0,)], ?}";
let "[0f, ff]" = $"{[15, 255u], 02x?}";
```

Structs can define `to_formatted_dbg_str(options)` to override debug output,
including inside containers. The method receives the original options with
debug enabled. It must return a `Str`. Errors propagate. Only an absent
method selects the default representation.

```eel
let Tag = fn(value) {
    let to_formatted_dbg_str = fn(opts) { "<" + opts.format(value). + ">" };
};
let "[<002A>]" = $"{[Tag(42)], 04X?}";
```

For display, custom structs can forward the options to a value of their choice.
`format_methods(to_formatted_str).` returns a module with one field,
`to_str`, which calls the supplied formatter with default options.

```eel
import std.fmt.{ FormatOptions, format_methods }

let Label = fn(name) {
    let to_formatted_str = fn(options) options.format(name).;
    let _ { to_str } = format_methods(to_formatted_str).;
};
FormatOptions.new()..width(5)..format(Label("eel")).
// "eel  "
```

## Arrays

Array literals use brackets: `[]` is empty, `[x]` has one element, and
`[x, y,]` has two. A trailing comma is optional. Elements are evaluated left
to right without forcing stored structs. Arrays have no runtime element tag
and can hold values of different types, including `unit`. They print in
brackets, for example `[42, unit]`. Rust's `[value; count]` repeat form is
not supported. Brackets are reserved delimiters, not identifier characters.

Array patterns match elements by position. `[]` matches only an empty array,
and `[a, b]` requires exactly two elements. One `..` can skip any number of
elements, including zero. `[first, .. as middle, last]` requires at least two
elements and binds `middle` to a new array containing the skipped elements.
The original array is unchanged. Neither `[]` nor `[..]` matches `unit` or
a tuple.

Import `std.array.Array` to use the constructor directly. `Array()` constructs
an empty array. As a pattern, `Array()` matches any
array, not just an empty one. Use `[]` or `items.is_empty().` to test for
emptiness.

`items.len().` returns the element count as a `uint`. `items.push_front(value).`
and `items.push_back(value).` return new arrays with `value` added at the
start or end.

`items.contains(value).` tests `element == value` in order and stops at the
first match. Each element it visits must have an `eq` method that accepts
`value` and returns a boolean. Comparison errors propagate. An empty array
returns `false` without comparing anything.
`items.concat(other).` returns a new array with the elements of `items`
followed by those of `other`, leaving both originals unchanged.
`items.repeat(n).` returns `n` copies of the whole array's elements in order.
It accepts an `int` or `uint` count and returns `[]` for zero or negative counts.
`items + other` calls `add`, an alias for `concat`, and `items * n` calls `mul`,
an alias for `repeat`.

`items.split_first().` returns `Option(Some((first, rest)))`, and
`items.split_last().` returns `Option(Some((rest, last)))`. Both return
`Option(None())` on empty arrays. `items.first().` and `items.last().` return
the corresponding element as an `Option`. `items.get(n).` takes a zero-based
`int` or `uint` index and returns `Option(None())` if out of bounds.
An element of `unit` is still present and is returned as `Option(Some(unit))`
when accessed directly.

`items.take(n).` returns the first `n` elements, and `items.drop(n).` returns
everything after them. Both accept `int` or `uint` counts and clamp them to
the range from zero to the array length. None of these methods changes `items`.

`items.iter().` returns a lazy iterator over the array in order.
No import is needed to call `items.iter().`.
`Array.from_iter(cursor).` builds an array from the cursor's items in order.

```eel
import std.array.Array

let numbers = Array().push_back(1)..push_back(2).;
let (rest, last) = numbers.split_last()..unwrap().;
{ (last, rest.len()., numbers.len().) }
// (2, 1u, 2u)
```

`Array.from_fn(n, f).` calls `f` on each unsigned index from zero up to but
excluding `n`. `map` and `filter` return arrays. `fold` works like
the iterator method. `fill(x).` replaces every element and `resize(n, x).`
truncates or pads with `x`.

`set(i, x).`, `update(i, f).` and `swap(i, j).` return a new array.
`insert(i, x).` allows insertion at the end. `remove(i).` returns
`(removed, rest)`. `swap_remove(i).` fills the gap with the last element.
`slice(start, end).` uses a half-open range. `split_at(i).` returns two
arrays. `reverse().`, `rotate_left(n).` and `rotate_right(n).` reorder items.
An invalid index, reversed range or rotation beyond the length raises an
error. Each bounds-sensitive operation has a `try_` form that returns an
option instead, such as `try_remove(i).` or `try_slice(start, end).`.

`windows(n).` yields overlapping arrays. `chunks(n).` yields disjoint arrays,
and `chunks_exact(n).` omits a short final chunk. Sizes must be positive.
All three iterators are double-ended and exact-sized.
`chunk_by(f).` keeps adjacent elements together while `f(left, right).` is
true. `split(f).` omits matching separators. Both support pulls from either
end, keeping each group in its original order. `chunk_by` always passes the
left element first, even during reverse traversal. `dedup`, `dedup_by` and
`dedup_by_key` keep the first of consecutive duplicates. `starts_with` and
`ends_with` test array prefixes and suffixes. `strip_prefix` and `strip_suffix`
return an optional remainder.

`sort`, `sort_by` and `sort_by_key` are stable. `sort_by(f).` expects an
`Ordering` from `f(a, b).`. `is_sorted`, `is_sorted_by` and `is_sorted_by_key`
test order. `is_sorted_by(f).` expects a boolean for each adjacent pair.
`binary_search(x).`, `binary_search_by(f).` and `binary_search_by_key(x, key).`
return `Ok(index)` on a match and `Err(insertion_index)` otherwise. The unary
comparator compares an item to the target. `partition_point(f).` returns the
length of the initial true partition.

```eel
let xs = [4, 2, 1, 2].sort().;
let lo = xs.partition_point(fn(x) { x < 2 }).;
let hi = xs.partition_point(fn(x) { x <= 2 }).;
xs.slice(lo, hi).
// [2, 2]
```

Arrays use a persistent vector:
`len` is constant time, and `set`, `push_back` and `split_last` touch only a
logarithmic number of nodes rather than copying all elements.

## Collections

Import the constructors you need from `std.collections`. Each constructor
creates an empty collection, for example `Map()`.
`Map()` as a pattern matches any map, including a nonempty one.

```eel
import std.collections.{ Map, Heap }

let prices = Map().insert("apple", 3)..insert("pear", 5).;
let queue = prices.values()..collect(Heap).;
let (largest, rest) = queue.pop()..unwrap().;
{ (largest, rest.len()., queue.len().) }
// (5, 1u, 2u)
```

All six collections provide `len().`, `is_empty().`, `to_array().` and
`iter().`. Iteration takes an array snapshot in the same order as `to_array`.
Updates use persistent data structures. Earlier versions remain usable and
share unchanged nodes with newer versions. For bulk construction, use
`cursor.collect(Map).` or `Map.from_iter(cursor).` to fill one container
from the collected items.

- `Map` and `TreeMap` take `(key, value)` pairs from an iterator.
  `insert(key, value).` replaces any previous value, so the last duplicate
  wins. Use `get(key).` for an option, `contains_key(key).` for a boolean
  and `remove(key).` for a map without that key. `iter().` yields pairs,
  while `keys().` and `values().` return iterators over each part.
- `Set` and `TreeSet` keep one copy of each key. Use `insert(key).`,
  `remove(key).` and `contains(key).`. Removing a missing key from a
  map or set leaves the contents unchanged.
- `Map` and `Set` use hash tries with unspecified iteration order.
  `TreeMap` and `TreeSet` use red-black trees and iterate in ascending key
  order. `first().` and `last().` return an optional pair for a tree map or
  key for a tree set.
- `Heap` is a max-priority queue. `push(item).` keeps duplicates, `peek().`
  returns the optional maximum and `pop().` removes one maximum. Iteration goes
  from largest to smallest. A cached maximum makes `peek` constant time.
  A red-black tree stores the remaining items, grouped by priority.
- `Deque` iterates front to back. Use `push_front(item).`, `push_back(item).`,
  `pop_front().` and `pop_back().` at either end. `front().`, `back().` and
  `get(index).` return options. Indices start at zero, and negative or
  out-of-range indices return `None`. Two persistent vectors store the ends.
  Popping from an empty side rebuilds the halves in linear time.

All six collections support `extend(cursor).` and `filter(f).`. Filtering
returns a collection of the same type. Use `iter()..filter(f).` for a lazy
iterator instead. A map's `filter` takes a predicate with separate key and
value arguments. Hash maps and sets compare for
equality independently of iteration order.

- Maps provide `get_or(key, default).`, `get_or_else(key, f).` and
  `insert_if_absent(key, value).`. `update(key, f).` changes existing
  entries only. `upsert(key, default, f).` inserts the default on a miss
  and applies `f` on a hit. `map_values(f).` preserves keys.
  `merge(other, f).` resolves conflicts with `f(left, right).`.
- Sets return new sets from `union`, `intersection`, `difference` and
  `symmetric_difference`. Use `is_subset`, `is_superset` and `is_disjoint`
  to test relationships.
- Trees use their native key order for `range(start, end).` (end excluded),
  `lower_bound(k).` (first key at least `k`) and `upper_bound(k).` (first key
  greater than `k`). Bounds return optional items. `split_off(k).` returns
  two trees split before `k`. `pop_first` and `pop_last` remove the extremes.
- `heap.to_sorted_array().` returns ascending items. Deques support `contains`,
  `reverse`, `set`, `swap`, `insert`, `remove`, `rotate_left` and `rotate_right`
  with the same bounds and `try_` forms as arrays.

All pops return `Option(Some((item, rest)))` or `Option(None())` when empty.
Map values and deque items can be any Eel value. Map keys, set members and
heap items use the same structural comparison. In ascending type order they
are `unit`, `Bool`, `Int`, `Uint`, `Float`, `Char`, `Str`, `Tuple` and
`Array`. Numeric types are distinct keys. Both floating-point zeros compare
equal and NaN is rejected. Tuples and arrays compare lexicographically and
must themselves contain only valid keys.

## Lazy iterators

`import std.iter.Iter` gives you the immutable iterator constructor. A call to
`xs.next().` returns `Option(Some((item, rest)))` or `Option(None())`. Continue
from `rest`; pulling `xs` again repeats the step. Results are not cached.

```eel
import std.array.Array
import std.iter.Iter
import std.opt.Option

let naturals = Iter.unfold(0, fn(n) { Option.some((n, n + 1)). }).;
naturals.map(fn(n) { n * n })..take(5)..collect(Array).
// [0, 1, 4, 9, 16]
```

Use `Iter.empty().`, `Iter.once(x).`, `Iter.repeat(x).`, `xs.iter().`, or
`Iter.range(start, end).` for common sources. `Iter.repeat(x).` yields `x` forever.
Use `Iter.repeat(x)..take(n).` when you need a finite prefix. Custom structs
can provide a zero-argument `iter` function.
`range` takes two signed or two unsigned integers, counts up, and excludes
`end`. `range_inclusive` includes it. `Iter.repeat_n(x, n).` repeats `x`
`n` times. `Iter.once_with(f).` and `Iter.repeat_with(f).` call `f().` on
demand. `Iter.successors(first, f).` starts with an option and calls `f`
on each present item to get the next option.

For a custom source, `Iter.unfold(state, advance).` calls
`advance(state).` on demand: return `Option.some((item, next_state)).` to yield, or
`Option.none().` to finish. If the step already returns an item paired with an
iterator, use `Iter.forward(step).` (equivalent to
`Iter(step, Option.none()., Option.none().)`). Use `Iter(..)` to match any iterator.

Array iterators, ranges, `empty`, `once`, `once_with`, `repeat`, and `repeat_n`
support pulls from either end. Each pull returns the remaining items in their
original order. Use the returned cursor to alternate ends:

```eel
let xs = [1, 2, 3, 4].iter().;
let 4u = xs.len().;
let (4, rest) = xs.next_back()..unwrap().;
let (1, middle) = rest.next()..unwrap().;
let 2u = middle.len().;
let [3, 2] = middle.rev()..collect(Array).;
```

`rev().` reverses traversal lazily. `nth_back(n).`, `rfind(predicate).`,
`rfold(acc, f).`, and `try_rfold(acc, f, pure).` work like their forward
counterparts starting at the back. `map`, `filter`, and `filter_map` preserve
this capability. `chain` preserves it when both inputs support it.

`xs.double_ended` holds an optional `DoubleEndedIter`. When present,
`xs.double_ended..unwrap()..next_back().` is equivalent to `xs.next_back().`.
Calling reverse methods on a forward-only cursor raises an error. An empty
double-ended cursor returns `Option.none().` from either end.

For a custom double-ended source, `Iter.from_ends(front, back).` constructs
`Iter(front, Option.some(DoubleEndedIter(back))., Option.none().)`. Both zero-argument steps
must return `Option.none().` when exhausted or `Option.some((item, rest)).`
with a double-ended cursor for the same sequence minus the selected item.

`xs.exact_size` holds an optional `ExactSizeIter`. When present, `xs.len().`
returns the remaining `Uint` count without pulling any items. Calling `len`
without an exact size raises an error. Use `count` to count by traversal.
Exact size is independent of double-ended support. For example, `repeat` is
double-ended but has no finite length.

Array iterators, `empty`, `once`, `once_with`, `repeat_n`, and ranges have
exact sizes when their lengths fit in `Uint`. `map` and `rev` preserve the
size. `chain` adds two known sizes, leaving the size unknown on overflow.
`filter` and `filter_map` cannot predict how many items will pass.

`take`, `drop`, `step_by`, `zip`, `enumerate`, and `chunks` preserve exact
size and support reverse pulls when all inputs are both exact-sized and
double-ended. Reverse pulls preserve forward grouping: `zip` skips unmatched
tails, `enumerate` keeps the original indices, and `chunks` yields any short
final chunk first, with the items inside each chunk still in forward order.

For a custom source, pass `Option.some(ExactSizeIter(n)).` as the third
argument to `Iter`, or use `Iter.from_sized_ends(front, back, n).` for a
double-ended source. Each successful pull must return a cursor with exactly
one fewer item. At zero, both ends must return `Option.none().`.

`map(f).`, `filter(predicate).`, `flatten().`, `take(n).`, and `drop(n).` wrap a
cursor without pulling it. `flatten().` turns an iterator of iterators into a
single iterator, yielding each inner iterator's items in order and skipping
empty ones. `take(n).` yields the first `n` items, and `drop(n).` skips them.
Both accept signed or unsigned counts. A nonpositive count makes `take` empty
without pulling the source, and makes `drop` skip nothing.

Other adapters are lazy too:

- `step_by(n).` yields the first item and then every `n`th item. `n` must be
  a positive signed or unsigned integer.
- `chain(other).` yields this cursor's items, then `other`'s. `zip(other).`
  yields pairs and stops when either cursor ends. Pass iterators to both.
- `intersperse(separator).` yields the separator between items, never before
  the first item or after the last. `enumerate().` yields `(index, item)`
  pairs starting at `0u`.
- `drop_while(predicate).` skips only the initial run of matching items.
  `take_while(predicate).` yields that run and stops at the first nonmatch.
- `filter_map(f).` yields the payloads of `Some` results and skips `None`.
  `map_while(f).` instead stops at the first `None`.
- `flat_map(f).` maps each item to an iterator, then flattens the result.
- `map_windows(size, f).` calls `f` with a replayable iterator over exactly
  `size` consecutive items, advancing one item per window. `size` must be a
  positive signed or unsigned integer. The full window is buffered before
  `f` runs, so partial windows are never passed to `f` and replaying a window
  does not pull the source again. Use `window.collect(Array).` if you need
  an array.
- `cycle().` restarts the original cursor at exhaustion. An empty cursor
  stays empty.

`count().` returns a `uint` count, and `last().` returns the last item as an
option. `nth(n).` returns the item at a zero-based signed or unsigned index
as an option, without pulling beyond it. A negative or out-of-range index
returns `None`.

`find(predicate).` returns the first matching item as an option.
`find_map(f).` returns the first `Some` from `f`. `position(predicate).`
returns the first matching item's zero-based `uint` index as an option.
`all(predicate).`, `any(predicate).`, and `none(predicate).` stop once the
answer is known. On an empty cursor they return `true`, `false`, and `true`,
respectively.

`fold(initial, f).` calls `f(acc, item).` in order. `reduce(f).` starts
with the first item instead of an initial value and returns an option.
`try_fold(initial, f, pure).` uses each result of `f` through its `bind` and
calls `pure(acc).` on success. `try_reduce(f, pure).` starts with the first
item and calls `pure(Option.some(value).).` on success or `pure(Option.none().).`
if empty. Use the same wrapper for `f` and `pure`, such as `Option.some` or
`Result.ok`. Both methods stop at `None` or `Err` without pulling the rest.

`max().` and `min().` return the selected item as an option, or `None` for
empty input. `max_by(f).` and `min_by(f).` call `f(best, item).` for each
item after the first and expect a `std.cmp.Ordering`. `max_by_key(f).` and
`min_by_key(f).` compare keys instead. On a tie, max methods choose the last
tied item and min methods choose the first.

`unzip().` collects a cursor of pairs
into a pair of arrays, preserving order. `sum().` and `product().` use `+`
and `*` starting with the first item, without coercing numeric types. On
empty input they return signed integer `0` and `1`, respectively.

`scan(state, f).` calls `f(state, item).` and yields the output from
`Option.some((output, next_state)).`, stopping on `None`. `zip_with(other, f).`
combines corresponding items. `chunks(n).` yields arrays. `positions(f).`
yields matching indices, and `rposition(f).` returns the last as an option.
`partition(f).` collects matching and remaining items into two arrays.
`eq` and `ne` compare contents in order.

`counts().` returns a map of items to unsigned frequencies. `counts_by(key).`
counts by key, and `group_by(key).` collects each group's items into an array.
`unique` and `unique_by` keep first occurrences using a set. `all_unique`
stops on the first duplicate. `dedup` skips only consecutive duplicates.

`sorted`, `sorted_by` and `sorted_by_key` collect and sort the input before
returning an iterator. `is_sorted`, `is_sorted_by` and `is_sorted_by_key`
test order as on arrays. `minmax` and `minmax_by_key` return an optional
pair. `join(separator).` converts items with `to_str` and joins them.
`cartesian_product(other).` yields pairs. `combinations(n).` and
`permutations(n).` collect the input and yield arrays of length `n`,
choosing distinct positions even when values repeat.

`cursor.collect(target).` calls `target.from_iter(cursor).` and returns its
result. Import `std.array.Array` to collect into an array with
`cursor.collect(Array).`, or `std.str.Str` to collect characters into a
string with `cursor.collect(Str).`. Custom types can provide a `from_iter`
function on the constructor or on an instance. Bound infinite sources with
`take` before collecting.

`cursor.try_collect(target).` calls `target.try_from_iter(cursor).` and returns
its result. Targets can use this method to report recoverable conversion
failures. There is no fallback to `from_iter`, and runtime errors aren't caught.

`cursor.sequence(pure).` runs the `bind` of each item in order, collects the
values passed to its continuation into an array, and calls `pure(array).`
when the cursor ends. On an empty cursor it returns `pure([]).`. All items
must use the same kind of wrapper as `pure`: use `Result.ok`, `Option.some`,
or `Io.return`.

The first pull happens when `sequence` is called. Further pulls happen only
when the preceding item's `bind` calls its continuation. This stops at the
first `Err` or `None` without pulling the rest, and lets `Io` defer those
pulls until the action runs.

## I/O actions

Import `std.io.Io` to build I/O actions. `Io.println(x).` builds an action to
print `x` on its own line. To run it, return the action as the result of a
file or REPL expression. No extra wrapper is needed:

```eel
import std.io.Io

Io.println(6).
// Prints 6 and returns unit.
```

`Io.return(x).` builds an action that yields `x` without doing I/O.
`Io.print(x).` and `Io.eprint(x).` write to standard output and standard
error, respectively, without adding a newline. `Io.println(x).` and
`Io.eprintln(x).` add a newline. All four call `x.to_str().` when the action
runs, write the resulting `Str` as-is, and yield `unit`. A missing method
or a result that isn't a `Str` is an error. This does not change how the
REPL displays expression results.

`Io.dbg(x).` is shorthand for `Io.println($"{x, ?}").`. It prints the
debug representation of any value on its own line.

`let args <- Io.args;` reads an array of strings. This action is a constant,
so it needs no `()`. In `eel script.eel data.tsv --verbose`, the array is
`["data.tsv", "--verbose"]`. Everything after the script path, including
`--`, is a script argument. Arguments must be valid Unicode. The REPL and
Rust's `run_file` supply `[]`; `run_file_with_args` accepts an explicit slice.

`std.io` exports `stdin` as a `Reader` and `stdout` and `stderr` as
`Writer`s. `writer.write(text).` writes a `Str` unchanged, and
`writer.flush().` flushes that writer. Both actions yield `unit`.
`stdin.is_terminal().`, `stdout.is_terminal().`, and `stderr.is_terminal().`
each build an action that yields `true` if that stream is connected to a
terminal, or `false` otherwise.

The following helpers delegate to `stdin.read_line().`, `stdin.read_char().`,
`stdin.read_all().` and `stdin.is_eof().`, respectively. Both forms share
the runner's input and flush standard output and standard error before
accessing it:

- `Io.getln().` returns an `Option` containing the next line as a `Str`.
  It removes the final LF or CRLF and preserves other whitespace. A blank
  line yields `Option(Some(""))`. A final line without a newline still
  yields `Some`. Only a read that starts at EOF yields `Option(None())`.
- `Io.getc().` returns an `Option` containing the next Unicode character,
  including a newline, or `Option(None())` at EOF.
- `Io.get_all().` reads through EOF and returns the remaining text as a
  `Str`, preserving line endings. At EOF it returns `""`.
- `Io.is_eof().` returns `true` at EOF without consuming input. It may
  wait for input or EOF before returning.

`first.bind(next).` builds an action that runs `first`, passes its result to
the unary function `next`, then runs the `Io` action that `next` returns.
For example, `Io.return(6)..bind(Io.println).` prints `6`. The first dot
after `return(6)` evaluates that call, and the second accesses `bind`.

Use `let x <- action;` to name the result for the rest of the expression:

```eel
import std.io.Io

let x <- Io.return(20).;
let y <- Io.return(x + 2).;
Io.println(y).;
Io.return(x + y).
// Prints 22 and returns 42.
```

`std.fs.File.new(path).` builds an action to open an existing file for
reading. For other modes, start with `OpenOptions.new().` (all flags off).
Each of `read`, `write`, `append`, `create`, `create_new` and `truncate`
takes a boolean and returns new options. Only `open(path).` builds an
action. Relative paths start at the process's working directory. Flags
follow Rust's `std::fs::OpenOptions`, including atomic `create_new`.

```eel
import std.fs.OpenOptions
import std.io.Io
import std.res.{ Result, Ok, Err }

let options = OpenOptions.new()..read(true)..write(true).;
let opened <- options.open("notes.txt").;
case opened {
    Result(Ok(file)) => {
        let line <- file.read_line().;
        Io.println(line.unwrap_or("").).;
        file.close().
    },
    Result(Err(message)) => Io.eprintln(message).
}
```

Both open actions return a `Result` containing a `File` or a `Str` error.
`file.reader` and `file.writer` are options containing the available views.
The file also provides their methods directly. Using a missing capability
fails when the action runs. File reads do not flush the console. Both views
share one position, and append writes always go to the end. `file.close().`
invalidates both views when run. Files stay open across REPL submissions
until closed or the session ends.

`Io` accepts only the bundled `Return`, `ReadChar`, `ReadLine`, `ReadAll`,
`IsEof`, `IsTerminal`, `Write`, `Flush`, `Open`, `Close`, `RandomRange`,
`RandomFloat`, and `Bind` plans.
`Bind(first, next)` requires `first` to be an `Io` action. These patterns
are checked when the constructors are applied, even if the actions are
never run. Aliases match, but user-defined constructors with the same
names do not. The runner checks that `next` is unary and returns an `Io`
action when run.

The runner leaves `Io` structs inside other values or in standalone REPL
bindings alone. When a plan runs, its result becomes the file's exit code
or the REPL's `it`. If the plan returns another `Io` struct, the REPL prints
it as a value and the file runner rejects it as an invalid exit code.

## Random values

`std.rng` builds `Io` actions. Running the same action twice makes two
independent draws, which may give the same result:

```eel
import std.rng
import std.io.Io

let roll = rng.range(1, 7).;
let first <- roll;
let second <- roll;
Io.println(first + second).
```

- `rng.range(low, high).` draws an integer uniformly from `low` inclusive
  to `high` exclusive. Both bounds must be `Int` or both `Uint`, and
  `low < high`. The result has the same type as the bounds.
- `rng.float().` draws a `Float` from `0.0` inclusive to `1.0` exclusive.
- `rng.bool().` draws `true` or `false` with equal probability.
- `rng.chance(0.25).` draws `true` with probability 25%. The probability
  must be a `Float` between `0.0` and `1.0`, inclusive.
- `rng.choose(items).` picks an array index uniformly and returns the
  element in an `Option`. An empty array yields `Option(None())`.

The generator is intended for general use, not cryptography.

## Operators

`let opl 1 sub = fn(a, b) { a - b }` declares a left-associative operator at
precedence `1`. `10 sub 3 sub 2` groups as `(10 sub 3) sub 2` and gives `5`.
With `opr`, it groups as `10 sub (3 sub 2)` and gives `9`.

Infix notation applies the function and evaluates its body in one step.
In call notation, the same operation takes a dot: `sub(10, 3).`.

Higher precedence numbers bind more tightly. Function application, the
trailing dot, and field access bind more tightly than infix operators.
Use parentheses to override the grouping.

`std.ops` defines the standard infix operators as functions that call a
member on the left operand. For example, `a + b` calls `a.add(b).`. Both
operands are evaluated before the member is called. A missing or
non-callable member raises a runtime error.

Define a member on a struct to use the corresponding operator:

```eel
let Counter = fn(value) {
    let add = fn(amount) Counter(value.add(amount).);
};
(Counter(40) + 2).value
// 42
```

The standard operators and custom operators without a declaration are left-associative:

| Precedence | Operators | Members |
| --- | --- | --- |
| 80 | `*`, `/`, `%` | `mul`, `div`, `mod` |
| 70 | `+`, `-` | `add`, `sub` |
| 60 | `<<`, `>>` | `shl`, `shr` |
| 50 | `&` | `bit_and` |
| 40 | `^` | `bit_xor` |
| 30 | `\|` | `bit_or` |
| 20 | `<`, `<=`, `>`, `>=` | `cmp` (except floats) |
| 10 | `==`, `!=` | `eq`, `ne` |
| 0 | Custom operators without `opl` or `opr` | |
| -10 | `&&` | `and` |
| -20 | `\|\|` | `or` |

Custom operators can use the numbers between these levels. For example,
precedence `75` binds more tightly than `+` but less tightly than `*`.

When two operators have the same precedence, the second operator's
associativity decides the grouping. Precedence and associativity follow the
binding's scope, including in recursive function bodies. A new binding
without `opl` or `opr` gets the default fixity.

You can put the same spec before a function parameter, a variable in a case
pattern, or a name bound by `<-`. For example, both expressions return `9`:

```eel
let apply = fn(opr 1 sub) { 10 sub 3 sub 2 };
apply(-).
```

```eel
case (-, 10) { (opr 1 sub, x) => { x sub 3 sub 2 } }
```

An annotated name must receive a function with exactly two parameters.

### Integer arithmetic

Eel supports signed and unsigned 64-bit integers. It does not implicitly
mix signed integers, unsigned integers, or floats. Out-of-range literals,
overflow in `+`, `-`, `*`, `/`, or `%`, unsigned subtraction below zero,
and integer division or remainder by zero are Eel errors in both debug
and release builds. The overflow rule includes both
`-9223372036854775808 / -1` and `-9223372036854775808 % -1`.

### Floating-point remainder

On floats, `%` computes the remainder after truncating the quotient toward
zero. For example, `-5.5 % 2.0` gives `-1.5`. Both operands must be floats, and
a divisor of `0.0` or `-0.0` raises an error.

### Bitwise operators

`&`, `|`, and `^` compute AND, OR, and XOR on two integers of the same
type or two booleans. They evaluate both operands and return a value of
the same type. For example, `6 & 3` gives `2`, and `true ^ true` gives
`false`.

`<<` and `>>` shift a signed or unsigned integer. The count can be signed
or unsigned and must be in `0..=63`, or Eel reports an error. The result
keeps the left operand's type. Left shifts discard bits that fall off the
top. Right shifts fill with the sign bit for signed integers and with
zeros for unsigned integers. For example, `-8 >> 2u` gives `-2`.

`x.complement().` flips all 64 bits of a signed or unsigned integer and
keeps its type. For example, `0.complement().` gives `-1`, and
`0u.complement().` gives `18446744073709551615u`. On booleans, it behaves
like `x.not().`. Import `std.ops.complement` to call the same member as
`complement(x).`.

### Comparisons and booleans

Comparisons return `true` or `false`, not `1` or `0`. `==` and `!=` compare
two values of the same primitive type or two values of the same supported
standard-library type:

- `Str` compares exact text, without Unicode normalization.
- `Array` and `Tuple` compare lengths first, then compare elements with `==`
  from left to right, stopping at the first unequal pair.
- `Option` and `Result` compare variants first. Two `None` values are equal.
  Matching `Some`, `Ok`, or `Err` variants compare their payloads with `==`.

If an element or payload comparison is reached but does not support `==`
with the given right operand, it raises an error. For these structs, `!=`
negates `==`. `Iter` and `Io` do not support equality.

`<`, `<=`, `>`, and `>=` call the left operand's `cmp` method and check
that it returns a `std.cmp.Ordering`. The three results are `Ordering(Less())`,
`Ordering(Equal())`, and `Ordering(Greater())`. Construct them with
`Ordering.less().`, `Ordering.equal().`, and `Ordering.greater().`.

```eel
import std.cmp.cmp_methods

let Point = fn(x, y) as point {
    let cmp = fn(Point(a, b)) x.cmp(a)..then_with(fn() y.cmp(b).).;
    let _ { order = _, eq, ne, lt = _, le = _, gt = _, ge = _, min, max, clamp } =
        cmp_methods(point, cmp).;
};
Point(1, 2) < Point(1, 3)
// true
```

`cmp` alone enables the four ordering operators. `cmp_methods` optionally
derives `eq`, `ne`, `lt`, `le`, `gt`, `ge`, `min`, `max`, and `clamp`.
Use separate `eq` and `ne` methods when equality differs from ordering.

`Ordering` has `is_lt`, `is_le`, `is_eq`, `is_ne`, `is_gt`, and `is_ge`
predicates. `reverse()` swaps less and greater. `then(other)` breaks ties
with another ordering. `then_with(f)` calls `f()` only on a tie.
Wrap values in `std.cmp.Reverse` to sort them in the opposite direction.

`std.cmp.cmp(a, b).` checks the result of `a.cmp(b).`. `min` chooses the
first value on ties and `max` the second. `min_by` and `max_by` take a
third argument, a two-argument function returning `Ordering`. `min_by_key`
and `max_by_key` take a one-argument key function instead.
`clamp(value, low, high)` raises an error if `low` sorts after `high`.

Primitive comparisons require matching types. Unit values tie, `false`
sorts before `true`, and characters and strings use Unicode code point order
without normalization. `Float.cmp` uses Rust's `f64::total_cmp`, including
NaNs and `-0.0` before `0.0`. Float operators keep IEEE behavior: signed
zeros compare equal and the four ordering operators return false for NaN.

Arrays, tuples, iterators, deques, tree sets and tree maps compare
lexicographically, stopping at the first difference. A proper prefix sorts
first. Trees use sorted iteration order, with map entries compared as
key-value pairs. `None` sorts before `Some`, and `Ok` before `Err`.
Matching variants compare their payloads.

Use `a && b`, `a || b`, and `a.not().` with booleans. Import `std.ops.not`
to write `not(a).`. `&&` binds more tightly than `||`. Both binary operators
evaluate both operands, even if the left operand already determines the result.

Use `if` to evaluate only one branch. Each condition must evaluate to a
boolean. You can chain any number of `else if` branches. The first true
condition selects its branch. If none are true, the required final `else`
branch runs. Enclose each branch body in braces.

```eel
if 2 < 1 { 0 } else if 2 < 3 { 42 } else { 1 }
// 42
```

## Recursive let groups

Use `let { ... }` when functions or templates need to refer to each other.
Each definition can refer to itself or any other binding in the group,
regardless of declaration order.

```text
let {
    odd = fn(n) { case n { 0 => 0, _ => even(n - 1). } };
    even = fn(n) { case n { 0 => 1, _ => odd(n - 1). } }
}
even(4).
// 1
```

A group contains one or more named `fn` or template (`#(...)` or `#{...}`)
literals separated by semicolons. The final semicolon inside the group is
optional, as is a semicolon after the group's closing `}`. If no expression
follows the group, the result is `unit`. A template's pattern and guard can
both refer to names in the group:

```eel
let {
    Positive = #(n) Box(n) if { n > 0 };
    Box = fn(n) { n }
}
Positive(42).
// 42
```

Use distinct names within the group. The names can shadow outer bindings,
and function parameters and template holes can shadow group bindings in
function bodies and template guards, respectively. A binding's `opl` or
`opr` declaration applies throughout the group and in the expression
that follows it.

See [`fib.eel`](examples/fib.eel) and the other files in [examples/](examples/).
