use std::{
    collections::HashMap,
    fs::{File, OpenOptions},
    io::{self, BufReader, Seek, SeekFrom, Write},
};

use super::*;

#[derive(Default)]
pub struct Files {
    next: u64,
    open: HashMap<u64, OpenFile>,
}

struct OpenFile {
    stream: BufReader<File>,
    readable: bool,
    writable: bool,
}

impl Write for OpenFile {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        // Seeking through BufReader accounts for unread lookahead and discards it.
        if !self.stream.buffer().is_empty() {
            self.stream.seek(SeekFrom::Current(0))?;
        }
        self.stream.get_mut().write(bytes)
    }

    fn flush(&mut self) -> io::Result<()> {
        self.stream.get_mut().flush()
    }
}

fn error(span: Span, message: &str) -> ActionError {
    ActionError::Diagnostic(Diagnostic::new(span, message))
}

impl Files {
    pub(super) fn open<'src>(
        &mut self,
        args: &[StructArg<'src>],
        env: &Env<'src>,
        span: Span,
    ) -> Result<ValueRef<'src>, ActionError> {
        let [
            path,
            append,
            create,
            create_new,
            read,
            truncate,
            write,
            ok,
            err,
        ] = args
        else {
            return Err(error(span, "Expected a bundled Open plan"));
        };
        let path = builtin::str::require_str(&path.value, span).map_err(ActionError::Diagnostic)?;
        // Open's constructor patterns have already checked all six flags.
        let flag = |arg: &StructArg| matches!(arg.value.as_ref(), Value::Prim(Prim::Bool(true)));
        let result = OpenOptions::new()
            .append(flag(append))
            .create(flag(create))
            .create_new(flag(create_new))
            .read(flag(read))
            .truncate(flag(truncate))
            .write(flag(write))
            .open(path);
        let (callback, value) = match result {
            Ok(file) => {
                let id = self.next;
                self.next += 1;
                self.open.insert(
                    id,
                    OpenFile {
                        stream: BufReader::new(file),
                        readable: flag(read),
                        writable: flag(write) || flag(append),
                    },
                );
                (ok, Value::Native(NativeValue::FileHandle(id)))
            }
            Err(e) => {
                let message = builtin::str::literal::create(e.to_string().into(), env, span)
                    .map_err(ActionError::Diagnostic)?;
                (err, message)
            }
        };
        interp::eval_unary_function(&callback.value, ValueRef::new(value), span)
            .map(ValueRef::new)
            .map_err(ActionError::Diagnostic)
    }

    fn get(
        &mut self,
        handle: &Value,
        span: Span,
        missing: &str,
    ) -> Result<&mut OpenFile, ActionError> {
        let Value::Native(NativeValue::FileHandle(id)) = handle else {
            return Err(error(span, missing));
        };
        self.open
            .get_mut(id)
            .ok_or_else(|| error(span, "File is closed"))
    }

    pub(super) fn reader(
        &mut self,
        handle: &Value,
        span: Span,
    ) -> Result<&mut dyn BufRead, ActionError> {
        let missing = "File is not open for reading";
        let file = self.get(handle, span, missing)?;
        if !file.readable {
            return Err(error(span, missing));
        }
        Ok(&mut file.stream)
    }

    pub(super) fn writer(
        &mut self,
        handle: &Value,
        span: Span,
    ) -> Result<&mut dyn Write, ActionError> {
        let missing = "File is not open for writing";
        let file = self.get(handle, span, missing)?;
        if !file.writable {
            return Err(error(span, missing));
        }
        Ok(file)
    }

    pub(super) fn close(&mut self, handle: &Value, span: Span) -> Result<(), ActionError> {
        let Value::Native(NativeValue::FileHandle(id)) = handle else {
            return Err(error(span, "Expected a file handle"));
        };
        self.open
            .remove(id)
            .ok_or_else(|| error(span, "File is closed"))?;
        Ok(())
    }
}
