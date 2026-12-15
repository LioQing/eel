mod common;

use std::{fs, process::Output};

use common::{SourceFile, assert_failure, assert_success, cli};

fn run(data: &SourceFile, body: &str) -> Output {
    let source = SourceFile::new(format!(
        r#"import std.fs.{{ File, OpenOptions }}
           import std.io.{{ Io, stdout, stderr }}
           import std.res.{{ Result, Ok, Err }}
           let path = "{}";
           {body}"#,
        data.0.file_name().unwrap().to_str().unwrap()
    ));
    cli()
        .arg(&source.0)
        .current_dir(data.0.parent().unwrap())
        .output()
        .unwrap()
}

#[test]
fn file_views_share_the_logical_position_after_lookahead_and_buffered_reads() {
    let data = SourceFile::new("abc\r\n🦀xyz");
    let output = run(
        &data,
        r#"
        let options = OpenOptions.new()..read(true)..write(true).;
        let Result(Ok(file)) <- options.open(path).;
        let reader = file.reader.unwrap().;
        let writer = file.writer.unwrap().;
        let false <- file.is_eof().;
        let unit <- writer.write("A").;
        let line <- file.read_line().;
        let unit <- stdout.write(line.unwrap().).;
        let ch <- reader.read_char().;
        let unit <- Io.println(ch.unwrap().).;
        let unit <- file.write("X").;
        let unit <- writer.flush().;
        let rest <- file.read_all().;
        let unit <- stderr.write(rest).;
        let true <- reader.is_eof().;
        file.close().
    "#,
    );
    assert_success(&output, "bc🦀\n", "yz");
    assert_eq!(fs::read_to_string(&data.0).unwrap(), "Abc\r\n🦀Xyz");
}

#[test]
fn opening_is_deferred_and_options_are_immutable() {
    let data = SourceFile::new("keep");
    let output = run(
        &data,
        r#"
        let base = OpenOptions.new().;
        let write = base.write(true)..create(true).;
        let _ = write.truncate(true)..open(path).;
        let Result(Err(message)) <- base.open(path).;
        let true = message.len(). > 0u;
        let Result(Err(_)) <- write.create_new(true)..open(path).;
        let Result(Ok(file)) <- write.write(false)..append(true)..read(true)..open(path).;
        let _ <- file.read_char().;
        let _ <- file.write("!").;
        file.close().
    "#,
    );
    assert_success(&output, "", "");
    assert_eq!(fs::read(&data.0).unwrap(), b"keep!");
}

#[test]
fn missing_capabilities_fail_only_when_run() {
    let data = SourceFile::new("");
    let output = run(
        &data,
        r#"
        let Result(Ok(file)) <- File.new(path).;
        let true = file.writer.is_none().;
        let _ = file.write("unused").;
        let true <- file.is_eof().;
        file.flush().
    "#,
    );
    assert_failure(&output, "not open for writing");
    let output = run(
        &data,
        r#"
        let Result(Ok(file)) <- OpenOptions.new()..append(true)..open(path).;
        let true = file.reader.is_none().;
        let _ <- file.writer.unwrap()..write("hello").;
        file.read_line().
    "#,
    );
    assert_failure(&output, "not open for reading");
    assert_eq!(fs::read(&data.0).unwrap(), b"hello");
}

#[test]
fn close_invalidates_previously_built_actions_even_after_reopening() {
    let data = SourceFile::new("content");
    for action in [
        "file.reader.unwrap()..read_char().",
        "file.writer.unwrap()..flush().",
    ] {
        let output = run(
            &data,
            &format!(
                r#"
            let Result(Ok(file)) <- OpenOptions.new()..read(true)..write(true)..open(path).;
            let saved = {action};
            let _ <- file.close().;
            let _ <- File.new(path).;
            saved
        "#
            ),
        );
        assert_failure(&output, "File is closed");
    }
}

#[test]
fn invalid_utf8_is_a_read_error() {
    let data = SourceFile::new([0xff]);
    let output = run(
        &data,
        "let Result(Ok(file)) <- File.new(path).; file.read_char().",
    );
    assert_failure(&output, "Failed to read input");
}
