# Eel

Eel is a toy functional language inspired by C++ template metaprogramming.
In Eel, `double(21)` gives you a value that holds `21`. You can read that
value back, or add a dot and run the function body to get `42`.

## Try it

Run `cargo run` from the repository root to start the interactive prompt:

```text
eel> let double = fn(n) { n * 2 }
eel> double(21)
double(n=21) { (n * 2) }
eel> double(21).n
21
eel> double(21).
42
```

`let` binds a name and `fn` defines a function. Eel calls the value you
get from applying a function a *struct*.
When a `let` binding is followed by an expression, separate them with `;`.

| Expression | What Eel does |
| --- | --- |
| `f(x)` | Evaluates the argument and stores it in a struct. The body waits. |
| `f(x).` | Runs the body and returns its result. |
| `f(x).name` | Looks up a parameter or local field, skipping the body's final expression. |

Type `:q` to quit. For a multiline example, enter `:{` on its own line,
paste the code, then enter `:}` on its own line.

Use `as name` after a function's parameter list to name the struct created by
that call. The alias is local to the body, where nested functions can capture
it. It does not add an argument or a field.

```eel
let Box = fn(value) as box {
    let get = fn() box.value;
};
Box(42).get().
```

## A list made of functions

Since a struct keeps its arguments, you can use functions to build data.
Here `nil()` is an empty list and `cons(x, tail)` adds `x` to the front:

```eel
let nil = fn() unit;
let cons = fn(x, tail) unit;

let length = fn(xs) {
    case xs {
        nil() => 0,
        cons(_, tail) => { 1 + length(tail). }
    }
};

length(cons(1, cons(2, nil()))).
// 2
```

`case` checks which function made the struct. Separate arms with `,`, unless
the arm body is a block. In the `cons` arm, `_`
ignores the first element and `tail` names the rest of the list. Neither
constructor needs a dot: only `length` needs to run.

The [full example](examples/cons.eel) also doubles each element and prints
both lists and their length. Run it with:

```sh
cargo run -- examples/cons.eel
```

In a file, the final integer sets the exit code (`0` to `255`); `unit`
means success. To print a result, import `Io` directly and return a print action:

```eel
import std.io.Io

Io.println(42).
```

## Validate TSV input

The [TSV validator example](examples/tsv_validator.eel) expects a nonblank
name and an unsigned integer age on each line, separated by a tab, with no
header. It counts valid rows or reports the first malformed row with its
line number on standard error and exits with status `1`.

```sh
eel examples/tsv_validator.eel data.tsv
printf 'Ada\t36\nGrace\t85\n' | cargo run -- examples/tsv_validator.eel
```

The validator reads `let args <- Io.args;` and matches the array against
`[path]` or `[]`. With a path it opens the file using `File.new(path).`;
without one it reads standard input. An unreadable file also exits with status `1`.

To enter rows by hand, run `cargo run -- examples/tsv_validator.eel`, then
end input with Ctrl+D on Unix or Ctrl+Z followed by Enter on Windows.

## Follow one row

Run [the row walkthrough](examples/row.eel) with `cargo run -- examples/row.eel`.
It gives the validator's `Row` a body so you can see when it runs:

```eel
let Row = fn(name, age) {
    let label = $"{name}: {age}";
    let next <- Io.return(age + 1u).;
    Io.println($"{label}, next year: {next}").
};
```

1. `Row("Ada", 36u)` creates a struct holding the two arguments.
2. `Row("Ada", 36u).label` returns `"Ada: 36"`. Lookup builds the fields
   by evaluating top-level `let` and `let { ... }` declarations in order,
   even for a parameter lookup like `.name`. It stops before the first
   `let ... <- ...`, so `next` isn't a field. The final expression supplies
   the body's result, not a field, so lookup skips it even without a `<-`.
3. `Row("Ada", 36u).` evaluates the body. The resulting I/O action binds
   `next` and prints `Ada: 36, next year: 37` when run.

The same struct also matches `Row(name, age)` without running the body.
The walkthrough narrows that pattern to `Row(name, Adult(age))` with
`let Adult = #(n) Uint() as n if n >= 18u;`. At runtime, `36u` passes
the guard and binds `age`. For `17u`, `case` tries the next arm.

See the full rules for [field access](LANGUAGE.md#field-access),
[constructor matching](LANGUAGE.md#structs-and-pattern-matching) and
[templates](LANGUAGE.md#templates).

## Where the idea came from

I wrote an [arithmetic expression evaluator with variable substitution][calc]
in C++ templates for fun. I wanted to try the same split between supplying
arguments and getting a result in a language of its own. The rough C++
equivalents of `f(x)` and `f(x).` are `f<X>` and `f<X>::Eval`. Eel runs
in an interpreter and checks types at runtime.

See the [C++ version of the list example](examples/cons.cpp) for a comparison,
or read the [Eel language reference](LANGUAGE.md) for pattern syntax, operator
precedence, modules, and the standard library.

[calc]: https://github.com/LioQing/pdwb/blob/7ac3a0958edebb3145c789f05b35ef2825f34ff5/ftcpp_calc/main.cpp#L512-L549
