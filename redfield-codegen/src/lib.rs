//! Shared infrastructure for redfield code generators.
//!
//! Each language emitter (`redfield-codegen-*`) consumes the parsed
//! [`redfield_parse::Document`]s and produces a list of [`OutputFile`]s
//! which `rdfc` writes to disk.

use redfield_parse::Document;

/// A single file produced by a code generator.
#[derive(Debug)]
pub struct OutputFile {
    /// Path of the file to write, relative to the working directory.
    pub filename: String,
    /// The full contents of the file.
    pub contents: String,
}

impl OutputFile {
    pub fn new(filename: impl Into<String>, contents: impl Into<String>) -> OutputFile {
        OutputFile {
            filename: filename.into(),
            contents: contents.into(),
        }
    }
}

/// The result of running a code generator over a set of documents.
pub type GenerateResult = Vec<OutputFile>;

/// Convenience alias for the inputs every emitter receives: the file stems
/// of the parsed documents (same order) and the documents themselves.
pub type Documents<'a> = (&'a [String], &'a [Document]);
