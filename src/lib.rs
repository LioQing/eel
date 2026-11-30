use std::{
    io::{self, IsTerminal},
    path::Path,
};

mod lang;
mod runner;

pub use runner::RunError;

#[derive(Clone, Copy, Debug)]
pub struct RunOptions {
    /// Enable bundled standard-library imports.
    pub std_enabled: bool,
    /// Automatically import prelude bindings when the standard library is enabled.
    pub prelude_enabled: bool,
}

impl Default for RunOptions {
    fn default() -> Self {
        Self {
            std_enabled: true,
            prelude_enabled: true,
        }
    }
}

/// Runs a source file and any returned `Io` action, then returns the exit code.
pub fn run_file(filename: impl AsRef<Path>) -> Result<u8, RunError> {
    run_file_with_options(filename, RunOptions::default())
}

/// Runs a source file with the specified standard-library options.
pub fn run_file_with_options(
    filename: impl AsRef<Path>,
    options: RunOptions,
) -> Result<u8, RunError> {
    runner::run_file(filename.as_ref(), options)
}

/// Runs the REPL on standard input, showing prompts only on a terminal.
pub fn run_repl() -> io::Result<()> {
    run_repl_with_options(RunOptions::default())
}

/// Runs the REPL with the specified standard-library options.
pub fn run_repl_with_options(options: RunOptions) -> io::Result<()> {
    let stdin = io::stdin();
    let stdout = io::stdout();
    let show_prompt = stdin.is_terminal() && stdout.is_terminal();
    runner::run_repl(stdin.lock(), stdout, io::stderr(), show_prompt, options)
}
