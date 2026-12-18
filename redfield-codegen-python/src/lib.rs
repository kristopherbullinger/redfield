//! Python code generator for redfield documents.
//!
//! TODO: emit type definitions, JSON codec, client stubs, and server stubs.

use redfield_codegen::{GenerateResult, OutputFile};
use redfield_parse::Document;

/// Generate Python source files for the given documents.
pub fn generate(filenames: &[String], documents: &[Document]) -> GenerateResult {
    let _ = (filenames, documents);
    Vec::<OutputFile>::new()
}
