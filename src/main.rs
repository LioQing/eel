use std::{env, fmt::Display, process::ExitCode};

const USAGE: &str = "Usage: eel [--no-std] [--no-prelude] [--] [<path-to-file>]";

fn main() -> ExitCode {
    let mut options = eel::RunOptions::default();
    let mut filename = None;
    let mut parse_options = true;

    for arg in env::args_os().skip(1) {
        if parse_options {
            if arg == "--no-std" {
                options.std_enabled = false;
                continue;
            }
            if arg == "--no-prelude" {
                options.prelude_enabled = false;
                continue;
            }
            if arg == "--" {
                parse_options = false;
                continue;
            }
            if arg.as_encoded_bytes().starts_with(b"--") {
                return exit_status(Err(format!(
                    "Unknown option `{}`\n{USAGE}",
                    arg.to_string_lossy()
                )));
            }
        }

        if filename.replace(arg).is_some() {
            return exit_status(Err(format!("Expected exactly one file argument\n{USAGE}")));
        }
    }

    if let Some(filename) = filename {
        exit_status(eel::run_file_with_options(filename, options).map(ExitCode::from))
    } else {
        exit_status(eel::run_repl_with_options(options).map(|()| ExitCode::SUCCESS))
    }
}

fn exit_status(result: Result<ExitCode, impl Display>) -> ExitCode {
    match result {
        Ok(code) => code,
        Err(error) => {
            eprintln!("{error}");
            ExitCode::FAILURE
        }
    }
}
