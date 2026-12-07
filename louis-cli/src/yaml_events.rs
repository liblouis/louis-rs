//! Owned events from the Rust libyaml port. Keep duplicate mapping keys and
//! libyaml's accepted flow indentation, as the C lou_checkyaml runner does.
use std::{ffi::CStr, mem::MaybeUninit};
use unsafe_libyaml::*;

#[derive(Debug, Clone, Copy)]
pub enum ScalarStyle {
    Plain,
    SingleQuoted,
    DoubleQuoted,
    Literal,
    Folded,
}
#[derive(Debug)]
pub enum Event {
    StreamStart,
    StreamEnd,
    DocumentStart,
    DocumentEnd,
    SequenceStart,
    SequenceEnd,
    MappingStart,
    MappingEnd,
    Scalar(String, ScalarStyle),
    Alias,
}
#[derive(Debug, Clone, Copy)]
pub struct Span(usize);
impl Span {
    pub fn line(self) -> usize {
        self.0
    }
}
#[derive(Debug, thiserror::Error)]
#[error("line {line}: {message}")]
pub struct ScanError {
    line: usize,
    message: String,
}

pub struct Events {
    parser: Box<yaml_parser_t>,
    // The parser borrows this allocation until it is deleted.
    _source: Vec<u8>,
    finished: bool,
}
impl Events {
    pub fn new(source: String) -> Result<Self, ScanError> {
        // SAFETY: libyaml initializes the zeroed parser in stable boxed storage.
        let mut parser = Box::new(unsafe { MaybeUninit::<yaml_parser_t>::zeroed().assume_init() });
        if !unsafe { yaml_parser_initialize(&mut *parser) }.ok {
            return Err(ScanError {
                line: 1,
                message: "could not initialize libyaml parser".into(),
            });
        }
        let source = source.into_bytes();
        // SAFETY: source's heap allocation stays alive and unchanged in Self;
        // parser deletion in Drop happens before that allocation is released.
        unsafe { yaml_parser_set_input_string(&mut *parser, source.as_ptr(), source.len() as _) };
        Ok(Self {
            parser,
            _source: source,
            finished: false,
        })
    }
}
impl Drop for Events {
    fn drop(&mut self) {
        // SAFETY: exactly one deletion of this initialized parser.
        unsafe { yaml_parser_delete(&mut *self.parser) };
    }
}
struct NativeEvent(yaml_event_t);
impl Drop for NativeEvent {
    fn drop(&mut self) {
        // SAFETY: only constructed after successful yaml_parser_parse.
        unsafe { yaml_event_delete(&mut self.0) };
    }
}
impl Iterator for Events {
    type Item = Result<(Event, Span), ScanError>;
    fn next(&mut self) -> Option<Self::Item> {
        if self.finished {
            return None;
        }
        let mut event = MaybeUninit::<yaml_event_t>::uninit();
        // SAFETY: parser is live and initialized; event is writable storage.
        if !unsafe { yaml_parser_parse(&mut *self.parser, event.as_mut_ptr()) }.ok {
            self.finished = true;
            let message = if self.parser.problem.is_null() {
                "YAML parse error".into()
            } else {
                // SAFETY: libyaml owns this NUL-terminated error until parser deletion.
                unsafe { CStr::from_ptr(self.parser.problem) }
                    .to_string_lossy()
                    .into_owned()
            };
            return Some(Err(ScanError {
                line: self.parser.problem_mark.line as usize + 1,
                message,
            }));
        }
        // SAFETY: a successful parse initialized event; NativeEvent owns its allocations.
        let event = NativeEvent(unsafe { event.assume_init() });
        let span = Span(event.0.start_mark.line as usize + 1);
        let value = match event.0.type_ {
            YAML_STREAM_START_EVENT => Event::StreamStart,
            YAML_STREAM_END_EVENT => {
                self.finished = true;
                Event::StreamEnd
            }
            YAML_DOCUMENT_START_EVENT => Event::DocumentStart,
            YAML_DOCUMENT_END_EVENT => Event::DocumentEnd,
            YAML_SEQUENCE_START_EVENT => Event::SequenceStart,
            YAML_SEQUENCE_END_EVENT => Event::SequenceEnd,
            YAML_MAPPING_START_EVENT => Event::MappingStart,
            YAML_MAPPING_END_EVENT => Event::MappingEnd,
            YAML_SCALAR_EVENT => {
                // SAFETY: type_ identifies the initialized scalar union member;
                // its buffer lives until NativeEvent drops, and length excludes NUL.
                let scalar = unsafe { event.0.data.scalar };
                let bytes =
                    unsafe { std::slice::from_raw_parts(scalar.value, scalar.length as usize) };
                let value = match std::str::from_utf8(bytes) {
                    Ok(value) => value.to_owned(),
                    Err(error) => {
                        return Some(Err(ScanError {
                            line: span.line(),
                            message: error.to_string(),
                        }));
                    }
                };
                let style = match scalar.style {
                    YAML_LITERAL_SCALAR_STYLE => ScalarStyle::Literal,
                    YAML_FOLDED_SCALAR_STYLE => ScalarStyle::Folded,
                    YAML_SINGLE_QUOTED_SCALAR_STYLE => ScalarStyle::SingleQuoted,
                    YAML_DOUBLE_QUOTED_SCALAR_STYLE => ScalarStyle::DoubleQuoted,
                    _ => ScalarStyle::Plain,
                };
                Event::Scalar(value, style)
            }
            _ => Event::Alias,
        };
        Some(Ok((value, span)))
    }
}
