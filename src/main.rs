use std::{env, fmt::Display, process::ExitCode};

const USAGE: &str = "Usage: eel [--] [<path-to-file> [<arg>...]]";

fn main() -> ExitCode {
    let mut args = env::args_os().skip(1);
    let filename = match args.next() {
        Some(arg) if arg == "--" => args.next(),
        Some(arg) if arg.as_encoded_bytes().starts_with(b"--") => {
            return exit_status(Err(format!(
                "Unknown option `{}`\n{USAGE}",
                arg.to_string_lossy()
            )));
        }
        filename => filename,
    };

    if let Some(filename) = filename {
        let Ok(args) = args
            .map(|arg| arg.into_string())
            .collect::<Result<Vec<_>, _>>()
        else {
            return exit_status(Err("Script arguments must be valid Unicode"));
        };
        exit_status(eel::run_file_with_args(filename, &args).map(ExitCode::from))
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
