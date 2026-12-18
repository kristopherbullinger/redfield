//! TypeScript/JavaScript code generator for redfield documents.
//!
//! TODO: emit type definitions, JSON codec, client stubs, and server stubs.
//! TypeScript and JavaScript share this emitter; `typescript` emits `.ts`
//! files and `javascript` emits `.js` files (no type annotations).

use redfield_codegen::{GenerateResult, OutputFile};
use redfield_parse::Document;

/// Generate TypeScript source files for the given documents.
pub fn generate_typescript(filenames: &[String], documents: &[Document]) -> GenerateResult {
    let _ = (filenames, documents);
    Vec::<OutputFile>::new()
}

/// Generate JavaScript source files for the given documents.
pub fn generate_javascript(filenames: &[String], documents: &[Document]) -> GenerateResult {
    let _ = (filenames, documents);
    Vec::<OutputFile>::new()
}
