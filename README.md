# Eel

Eel is a toy functional language inspired by C++ template metaprogramming.
Applying a function with `f(x)` gives you a value Eel calls a *struct*. Add
a trailing dot, `f(x).`, to evaluate the function body and get its result.
Use `f(x).name` to get a binding from the function's local scope instead.

## Try it

Start the REPL with `cargo run` from the repository root:

```text
eel> let double = fn(n) { n * 2 }
eel> double(21)
double(n=21) { (n * 2) }
eel> double(21).
42
```

To run a file, pass its path after `--`:

```bash
cargo run -- examples/cons.eel
```

The file runner uses the final value as the exit code. It accepts integers
from `0` to `255` and treats `unit` as `0`. For any other value, it reports
an error and exits with code `1`. Use `io.Io(io.print(value).)` to print a value
and exit with code `0`.

The REPL prints each expression result and saves it as `it`. A standalone
`let` or `let { ... }` adds immutable bindings without changing `it`. To
enter an expression or declaration across multiple lines, put `:{` and `:}`
on their own lines around it. Type `:help` for commands or `:quit` (`:q`)
to exit. The REPL also accepts piped input without printing prompts.

Files run directly and the REPL start with `io` bound to the bundled
`std/io` module. Pass `--no-prelude` to skip this automatic binding while
still allowing `let io = import "std/io"`. Pass `--no-std` to disable both
the prelude and explicit bundled imports:

```bash
cargo run -- --no-std examples/fib.eel
cargo run -- --no-prelude
```

This does not disable ordinary file imports or the runner's I/O plan
protocol.

## Structs and pattern matching

Eel evaluates the arguments when you apply a function, then stores their
values in the struct. A `case` pattern like `cons(x, xs)` looks up `cons` in
the scope of the `case` and matches structs made by that function definition.
An alias matches too, but a new definition with the same name does not.
The pattern unpacks the arguments without evaluating the body. That's how the same `fn`
declaration can work as a function or as a data constructor.

```text
let cons = fn(x, xs) unit
let nil = fn() unit

let length = fn(xs) {
    case (xs) {
        nil() => 0
        cons(_, tail) => { 1 + length(tail). }
    }
}

length(cons(1, cons(2, nil()))).
// 2
```

Here `cons` and `nil` are list constructors. Their bodies return `unit`,
but the list code never evaluates them. The full
[list example](examples/cons.eel) also defines `map`, which takes a function
as an argument and uses `f(x).` to compute each new element.

### Wildcards, alternatives, and aliases

- `_` matches any value without binding a name. `_name` is a normal binding.
- `p | q` tries the alternatives from left to right. Every alternative must
  bind the same names the same number of times, with the same operator
  annotations. The names can appear in different positions.
- `name @ p` binds the entire matched value to `name`, in addition to any
  names bound by `p`. `@` binds more tightly than `|`, so write
  `name @ (p | q)` to capture whichever alternative matched.

```eel
case (1, 42) {
    whole @ ((0, n) | (1, n)) => (whole, n)
    _ => unit
}
// ((1, 42), 42)
```

These patterns also work in `let`, function parameters, and `let ... <- ...`.
The characters `|` and `@` are reserved for patterns.

### Field access

`f(x).name` evaluates the `let` and `let { ... }` declarations at the top
level of the function body, then returns the latest local binding named
`name`. This includes names introduced by parameter and `let` patterns.
The final expression is skipped, and field access stops before the first
`let ... <- ...` without running it. Errors in the `let` initializers that
do run are still reported.

```eel
let make = fn(x) {
    let double = (x * 2)
    unit
}
make(21).double
// 42
```

Captured names and bindings inside nested blocks or `case` arms aren't
fields. A missing name is a runtime error. A field that holds a struct or
function returns that value without forcing it, so accesses and calls can
be chained. The field name must immediately follow the dot, so `f(x). + 1`
still adds `1` to the result of `f(x).`.

### File imports

`import "./list.eel"` loads a file when the import expression runs and
returns a struct, as if the file were the body of `fn() { ... }()`.
Write the file as an ordinary expression, ending with `unit` if it only
defines bindings.

```eel
let list = import "./list.eel"
let xs = list.cons(1, list.cons(2, list.nil()))
list.length(xs).
// 2
```

The top-level bindings are fields. Accessing a field evaluates declarations
without running the final expression. Use `list.` to evaluate the full body.
An imported module sees built-ins, not the caller's bindings, prelude, or
operator declarations. To use I/O in one, write `let io = import "std/io"`.

Import paths starting with `std/` refer to modules embedded in the interpreter.
To load a local file under a folder named `std`, use `./std/...` instead.
Other relative paths are resolved from the file containing the import, or from
the working directory for REPL input. The path must be double-quoted;
backslashes are literal. Each resolved file is loaded once per run or REPL
session, so constructors from different imports of the same file match.
An explicit `import "std/io"` and the prelude binding use the same module.
Imports can refer back to one another as values, but a field or result that
depends on itself is an error.

Try `cargo run -- examples/imports/main.eel` for a runnable example.

### Tuples

Tuples are positional values. `(x, y)` is a pair, `(x,)` is a one-element
tuple, `(x)` just groups `x`, and `()` is another spelling of `unit`. A
trailing comma is allowed. `f(x, y)` passes two arguments, while `f((x, y))`
passes one tuple. Tuple elements are evaluated left to right, but a struct
stored in a tuple is not forced.

```text
let point = (20, (22,))
case point {
    (x, (y,)) => { x + y }
    _ => 0
}
// 42
```

Tuple patterns match by position and require the same number of elements.
You can use any `case` pattern on the left of `let`, including in standalone
REPL declarations:

```text
let (x, (y,)) = (20, (22,))
x + y
// 42
```

If the value doesn't match, Eel reports a runtime error at the pattern.
None of the names or operator declarations from a failed match take effect.

Function parameters use the same patterns. `fn((x, y)) { x + y }` takes one
pair, while `fn(x, y) { x + y }` takes two arguments. Arguments must match
when the function is applied, even if you never force its body with `.`.
The resulting struct still stores the original arguments by position.

As with calls elsewhere in Eel, whitespace before `(` does not separate
expressions. If a tuple starts the body of a `let`, use a block, as in
`let x = 1 { (x,) }`. In a `case`, a tuple pattern following an arm body
can look like a call on that body. Put the tuple arm first when possible,
or use a nested `case` to separate the arms.

## Where the idea came from

I wrote an [arithmetic expression evaluator with variable substitution][calc]
in C++ templates for fun. I wanted to try the same split between supplying
arguments and getting a result in a language of its own.

This is similar to `thunk` and `force` in call-by-push-value (CBPV):
`f(x)` suspends the function body, and `f(x).` runs it.

The rough C++ equivalents of `f(x)` and `f(x).` are `f<X>` and `f<X>::Eval`.
In the [C++ version of the list example](examples/cons.cpp), template
specializations do the work of the `case` arms. Eel runs in an interpreter
and checks types at runtime.

## Monad operations

Use a tuple to pair a binary `bind` function with a unary `return` function.
Destructure the pair to bring both operations into scope:

```text
let increment = fn((bind, return), action) {
    let x <- action
    return(x + 1).
}

let Identity = (fn(x, next) next(x)., fn(x) x)
increment(Identity, 41).
// 42
```

`io.IoMonad` is the tuple `(io.io_bind, io.io_return)`. There is no global `bind` or
`return`: the `(bind, return)` pattern above introduces both locally.
With the same `increment`, `io.Io(increment(io.IoMonad, io.io_return(41).).)` runs
the I/O plan as the final expression.

## I/O actions

`io.print(x).` builds a plan to print `x`. To run the plan, return it from a
file or REPL expression wrapped in `io.Io(...)`:

```text
io.Io(io.print(6).)
// Prints 6 and returns unit.
```

`io.io_return(x).` builds a plan that yields `x` without doing I/O. When run, plans
from `io.print(x).` and `io.eprint(x).` write to standard output and standard
error, respectively, and return `unit`.

`io.io_bind(first, next).` builds a plan that runs `first`, then applies and
evaluates the unary function `next` with the result. You can also bind it to a
local name with `let bind = io.io_bind` and write `first bind next`.

Use `let x <- action` to name the result for the rest of the expression:

```text
io.Io(
    let (bind, return) = io.IoMonad
    let x <- return(20).
    let y <- return(x + 2).
    let _ <- io.print(y).
    return(x + y).
)
// Prints 22 and returns 42.
```

`let x <- action rest` means `action bind fn(x) { rest }`, using the `bind`
in scope. A user-defined `bind` works the same way. As with `let x = ...`,
parenthesize an infix expression on the right of `<-`. Use `_` when you
don't need the result.

For example, `let (x, y) <- action rest` means
`action bind fn((x, y)) { rest }`. If `bind` skips the continuation,
no match is attempted.

The runner recognizes the `std/io` wrapper `Io` and plan constructors
`IoReturn`, `Print`, `Eprint`, and `IoBind` by constructor identity, just like
pattern matching. Aliases work, but user-defined constructors with the same
names do not trigger I/O. The runner reports malformed plans when it reaches
them.

The runner leaves `Io` structs inside other values or in standalone REPL
bindings alone. When a plan runs, its result becomes the file's exit code
or the REPL's `it`. If the plan returns another `Io` struct, the REPL prints
it as a value and the file runner rejects it as an invalid exit code.

## Operators

`let opl 1 sub = fn(a, b) { a - b }` declares a left-associative operator at
precedence `1`. `10 sub 3 sub 2` groups as `(10 sub 3) sub 2` and gives `5`.
With `opr`, it groups as `10 sub (3 sub 2)` and gives `9`.

Infix notation applies the function and evaluates its body in one step.
In call notation, the same operation takes a dot: `sub(10, 3).`.

Higher precedence numbers bind more tightly. Function application, the
trailing dot, and field access bind more tightly than infix operators.
Use parentheses to override the grouping.

Built-in operators are left-associative:

| Precedence | Operators |
| --- | --- |
| 4 | `*`, `/`, `%` |
| 3 | `+`, `-` |
| 2 | `<`, `<=`, `>`, `>=` |
| 1 | `==`, `!=` |

Other operators default to precedence `0` and left associativity. When two
operators have the same precedence, the second operator's associativity
decides the grouping. Precedence and associativity follow the binding's
scope, including in recursive function bodies. A new binding without `opl`
or `opr` gets the default fixity.

You can put the same spec before a function parameter, a variable in a case
pattern, or a name bound by `<-`. For example, both expressions return `9`:

```eel
let apply = fn(opr 1 sub) { 10 sub 3 sub 2 }
apply(-).
```

```eel
case (-, 10) { (opr 1 sub, x) => { x sub 3 sub 2 } }
```

An annotated name must receive a function with exactly two parameters.

### Integer arithmetic

Eel uses signed 64-bit integers and does not implicitly mix integers and
floats. Out-of-range integer literals, overflow in `+`, `-`, `*`, `/`, or
`%`, and integer division or remainder by zero are Eel errors in both
debug and release builds. The overflow rule includes both
`-9223372036854775808 / -1` and `-9223372036854775808 % -1`.

## Recursive function groups

Use `let { ... }` when functions need to call each other. Each member can
call itself or any other member, regardless of declaration order.

```text
let {
    odd = fn(n) { case n { 0 => 0 _ => even(n - 1). } }
    even = fn(n) { case n { 0 => 1 _ => odd(n - 1). } }
}
even(4).
// 1
```

A group contains one or more `fn` definitions. Use distinct names within
the group, with no separators between members. The names can shadow outer
bindings, and a function parameter can shadow a group member in its own
body. A member's `opl` or `opr` declaration applies throughout the group
and in the expression that follows it.

See [`fib.eel`](examples/fib.eel) and the other files in [examples/](examples/).

[calc]: https://github.com/LioQing/pdwb/blob/7ac3a0958edebb3145c789f05b35ef2825f34ff5/ftcpp_calc/main.cpp#L512-L549
