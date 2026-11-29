# Writing tests

Choose the smallest test that would catch the bug. Look for the same rule in the owning module before adding another case.

- **Unit tests:** Put a rule owned by one stage in its `#[cfg(test)] mod tests`. For example, check token boundaries in `src/lang/lex.rs`, grouping in `fixity.rs`, and integer overflow in `builtin.rs`. Assert the value, span, or error that the stage returns.
- **Language integration:** When the interaction between stages matters, put a short Eel expression in the matching module under `src/lang/tests/`. Its helpers parse, resolve, and evaluate in memory with the builtins. Use `assert_returned` for an integer result, `eval` for other values, and `assert_error` for evaluator errors. No temporary file, prelude, or printing is needed.
- **Public API:** Test what Rust callers receive in `tests/api.rs`, for example the `RunError` variant returned by `eel::run_file`.
- **End to end:** Use the compiled `eel` binary when the assertion depends on running the application: command-line flags, exit status, output streams, diagnostic paths, filesystem imports, or a REPL session. Extend the relevant suite under `tests/` and reuse `tests/common/`. Keep fixtures isolated; never change the test process's working directory. A shipped example can serve as the success path.

Name each test for the behavior it protects. Prefer one representative input and the boundary or failure case that behaves differently. Use a short table when the same assertion applies to several distinct cases, and include the input in failure messages. Avoid repeating a whole language matrix through the CLI. For diagnostics, check the relevant message, label, or location rather than snapshotting the terminal layout.

Run a focused test while editing (`cargo test --lib lang::tests::patterns` or `cargo test --test repl`), then `cargo fmt --check` and `cargo test` before submitting.
