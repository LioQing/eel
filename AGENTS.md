# Eel

## Where changes belong

- In `src/lang/`, `parse::expr_and_item_parsers()` shares grammar between files/imports (expressions) and the REPL (items, including standalone `let`). Operator chains stay flat in `SyntaxExpr` until `fixity.rs` resolves them into `Expr` for `interp.rs`. Both ASTs live in `declare.rs`.
- The CLI delegates through `src/lib.rs` to `src/runner/`. Keep I/O execution out of `interp.rs`: `io_action.rs` runs top-level `Io` results by bundled constructor identity, not by name. Register bundled modules and their prelude policies in `src/runner/bundled.rs`. Sources are embedded with `include_str!`, not discovered from disk. Expose public children through `src/std/mod.eel`.
- `src/runner/source.rs` assigns disjoint byte ranges to files and REPL submissions so saved AST spans still identify their defining source. File imports resolve from that source, not the caller. Convert bytes to character offsets only when rendering diagnostics for Ariadne.

## Coding conventions

- When pulling methods into an Eel implementation, destructure exhaustively. Use `name = _` for each omitted field instead of `..` so new methods require an explicit decision.
- Group shared language types in `src/lang/declare.rs` by stage and construct (patterns, calls, `let`). Keep `Display` and `SpanlessPartialEq` implementations beside their types where applicable. Use `spanless_eq` for AST shape tests and assert spans separately when they matter. For new resolved nodes or patterns, check the span traversal in `builtin::with_span`.
- In `parse.rs`, group named Chumsky combinators by construct inside `expr_and_item_parsers()`. Reuse grammar pieces such as `parenthesized` and `let_head` across contexts. Use `.labelled(...)` at grammar boundaries and `Rich::custom` at the offending span for syntax validation.
- Keep binding rules shared: use `Patt::visit_binders` for binder traversal, and extend the shared `resolve_let`/`resolve_let_rec` and `bind`/`bind_rec_group` helpers rather than duplicating rules in the REPL. Commit bindings and REPL fixity updates only after validation succeeds.
- Return structured `Diagnostic`s from language code. Put the primary span on the failing construct and use `.with_related(...)` for context such as an argument, initializer, or import site. Leave rendering to `SourceMap`.

## Writing tests

Choose the smallest test that would catch the bug. Check the owning module for an existing case before adding one.

- **Unit:** Test single-stage rules in the owning `#[cfg(test)] mod tests` (token boundaries in `lex.rs`, grouping in `fixity.rs`, overflow in `builtin/prim.rs`). For REPL state or prompt behavior that does not need a child process, use the in-memory helpers in `src/runner/repl.rs`.
- **Language integration:** Put short Eel expressions that exercise multiple stages in `src/lang/tests/`. Its helpers run in memory with builtins and `std.ops` bindings but no imports. Use `assert_returned` for signed integer results, `eval` for other values, and `assert_error` for evaluator errors.
- **Public API:** Assert Rust-facing results such as `eel::run_file`'s `RunError` variants in `tests/api.rs`. Expected diagnostics can print to stderr even when these tests pass.
- **End to end:** Use the binary for process behavior (flags, exit status, streams, diagnostic paths, filesystem imports, or piped REPL input). Reuse `tests/common/`, which launches Cargo's `CARGO_BIN_EXE_eel`. Isolate fixtures and set the child command's `.current_dir()` when needed, never the test process's. A file's final integer is its exit status, not stdout (`examples/fib.eel` exits with 55).

Avoid repeating a language matrix through the CLI. Use a representative input and a distinct boundary or failure case. Assert diagnostic messages, labels, or locations, not the terminal layout.

Run focused tests with `cargo test --lib lang::tests::patterns` or `cargo test --test repl`. For one test, replace the library filter with the test name or add the name after `--test repl`. Then run `cargo fmt --check` and `cargo test` before submitting.
