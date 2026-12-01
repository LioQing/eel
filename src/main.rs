use std::{env, fmt::Display, process::ExitCode};

const USAGE: &str = "Usage: eel [--] [<path-to-file>]";

fn main() -> ExitCode {
    let mut filename = None;
    let mut parse_options = true;

    for arg in env::args_os().skip(1) {
        if parse_options {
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
        exit_status(eel::run_file(filename).map(ExitCode::from))
    } else {
        exit_status(eel::run_repl().map(|()| ExitCode::SUCCESS))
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
