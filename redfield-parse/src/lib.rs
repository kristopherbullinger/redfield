#![deny(elided_lifetimes_in_paths)]
use serde::{Deserialize, Serialize, Serializer};
use std::collections::{hash_map::Entry, BTreeSet, HashMap, HashSet};

use compact_str::CompactString;
mod lexer;
mod parser;

#[derive(Debug)]
pub struct Error(Error_);
impl std::error::Error for Error {}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "file: {}", self.0.filename)?;
        match self.0.type_ {
            ErrorType::Io(ref e) => writeln!(f, "caused by: io error: {}", e)?,
            ErrorType::Parse(ref p) => writeln!(f, "caused by: syntax error: {}", p)?,
            ErrorType::ImportCycle => writeln!(f, "import cycle detected")?,
        };
        Ok(())
    }
}

#[derive(Debug)]
struct Error_ {
    filename: String,
    type_: ErrorType,
}

#[derive(Debug)]
enum ErrorType {
    Io(std::io::Error),
    Parse(parser::ParseError),
    ImportCycle,
}

fn parse_raw_document_from_file(
    path: impl AsRef<str>,
    token_gen: &mut parser::TokenGenerator,
) -> Result<parser::Document, Error> {
    let path = path.as_ref();
    // - read contents of file
    let contents = std::fs::read_to_string(path).map_err(|e| {
        Error(Error_ {
            filename: path.to_string(),
            type_: ErrorType::Io(e),
        })
    })?;
    let doc = parser::parse_raw_document_from_str(contents.as_str(), token_gen).map_err(|e| {
        Error(Error_ {
            filename: path.to_string(),
            type_: ErrorType::Parse(e),
        })
    })?;
    Ok(doc)
}

/// Parse the given file and all of its dependencies
pub fn parse_file(p: impl AsRef<str>) -> Result<(Vec<String>, Vec<Document>), Error> {
    let mut token_gen = parser::TokenGenerator::new();
    let mut path = camino::Utf8PathBuf::from(p.as_ref());
    // - read contents of file
    let doc = parse_raw_document_from_file(path.as_str(), &mut token_gen)?;
    // Vec<Document> <- "FileToken" is the position in this vec of a file, root file is position 0
    // push first document into sink
    // initialize stack with 0
    // pop item off stack
    // retrieve from sink with stack item
    // for all imports which haven't already been visited,
    //   parse the document, put it into the sink, push
    //   its id into the stack, and mark it as seen
    let mut docs: Vec<parser::Document> = vec![doc];
    let mut imports: BTreeSet<(usize, usize)> = BTreeSet::new();
    let mut filenames: Vec<CompactString> = vec![path.file_stem().unwrap().into()];
    // map of filename without extension to the position in docs
    let mut document_ids: HashMap<CompactString, usize> = HashMap::default();
    {
        let mut stack = vec![0];
        while let Some(doc_id) = stack.pop() {
            for d in 0..docs[doc_id].imports.len() {
                let doc = &docs[doc_id];
                let import = &doc.imports[d];
                let imported_doc_id: usize = match document_ids.entry(import.name.value.clone()) {
                    Entry::Occupied(o) => *o.get(),
                    Entry::Vacant(v) => {
                        path.pop();
                        filenames.push(import.name.value.clone());
                        path.push(format!("{}.rdf", import.name.value));
                        let imported_doc =
                            parse_raw_document_from_file(path.as_str(), &mut token_gen)?;
                        let imported_doc_id = docs.len();
                        v.insert(imported_doc_id);
                        docs.push(imported_doc);
                        stack.push(imported_doc_id);
                        imported_doc_id
                    }
                };
                imports.insert((doc_id, imported_doc_id));
            }
        }
    }
    let docs = resolve_deps(docs, &*filenames, &imports)?;
    let fnames = filenames.into_iter().map(|s| s.to_string()).collect();
    Ok((fnames, docs))
}

/// The name of a type or field.
#[derive(Debug, Deserialize, Serialize)]
pub struct Ident(CompactString);

/// The name of a type along with its namespace, if it was imported from another document.
#[derive(Debug, Deserialize, Serialize)]
pub struct UserType {
    #[serde(default)]
    pub namespace: Option<Ident>,
    pub name: Ident,
}

impl Ident {
    pub fn as_str(&self) -> &str {
        self.0.as_str()
    }
}

/// Represents a parsed and validated Redfield document.
#[derive(Debug, Deserialize, Serialize)]
pub struct Document {
    /// The names of other documents imported by this one.
    pub imports: Vec<Import>,
    /// The services and their procedures defined in the document.
    pub services: Vec<Service>,
    /// A list of top-level user-authored messages in the document.
    pub messages: Vec<Message>,
    /// A list of top-level user-authored oneofs in the document.
    pub oneofs: Vec<OneOf>,
    /// A list of top-level user-authored messages in the document.
    pub enums: Vec<Enum>,
}

#[derive(Debug, Deserialize, Serialize)]
pub struct Import {
    pub name: CompactString,
    #[serde(default)]
    pub alias: Option<CompactString>,
}

/// A service is a group of procedures hosted at a single URL.
#[derive(Debug, Deserialize, Serialize)]
pub struct Service {
    /// The name of the service.
    pub name: Ident,
    /// The procedures (or "endpoints") available in this service.
    pub procedures: Vec<Procedure>,
    /// The endpoint where the service is hosted, if specified.
    #[serde(default)]
    pub base_url: Option<String>,
}

/// A procedure is a single operation or "endpoint" exposed by a service.
#[derive(Debug, Deserialize, Serialize)]
pub struct Procedure {
    pub verb: Verb,
    pub name: Ident,
    pub input: Option<UserType>,
    pub output: Option<UserType>,
}

/// The Verb corresponds to which HTTP Verb is associated with a procedure.
#[derive(Copy, Clone, PartialEq, Eq, Debug, strum::FromRepr)]
#[repr(u16)]
pub enum Verb {
    Get = 0,
    Post = 1,
}

impl<'de> Deserialize<'de> for Verb {
    fn deserialize<D>(d: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let n: u16 = Deserialize::deserialize(d)?;
        Verb::from_repr(n).ok_or_else(|| serde::de::Error::custom("unknown enum variant"))
    }
}

impl Serialize for Verb {
    fn serialize<S>(&self, s: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        let n = *self as u16;
        u16::serialize(&n, s)
    }
}

/// An Enum is a C-like enum, with each variant having a single integer value. It optionally also has an `UNKNOWN`
/// variant for capturing values not specified in the source document.
#[derive(Debug, Deserialize, Serialize)]
pub struct Enum {
    pub name: Ident,
    pub variants: Vec<EnumVariant>,
    pub has_unknown: bool,
}

#[derive(Debug, Deserialize, Serialize)]
pub struct EnumVariant {
    pub name: Ident,
    pub value: u16,
}

/// A OneOf is similar to a `Message`, but it will always have exactly one of its variants set at a time.
#[derive(Debug, Deserialize, Serialize)]
pub struct OneOf {
    pub name: Ident,
    /// A list of top-level user-authored messages in this OneOf.
    pub messages: Vec<Message>,
    /// A list of top-level user-authored oneofs in this OneOf.
    pub oneofs: Vec<OneOf>,
    /// A list of top-level user-authored messages in this OneOf.
    pub enums: Vec<Enum>,
    pub variants: Vec<OneOfVariant>,
}

#[derive(Debug, Deserialize, Serialize)]
pub struct OneOfVariant {
    /// The name or label for this variant.
    pub name: Ident,
    pub field_number: u16,
    #[serde(rename = "type")]
    pub type_: Type,
    /// For code generation purposes, whether this variant should be put behind a pointer.
    pub requires_indirection: bool,
}

/// A redfield type: a builtin container wrapping other types, a base type,
/// or a user-defined type.
#[derive(Debug, Deserialize, Serialize)]
pub enum Type {
    /// A base (primitive) type such as `u32` or `string`.
    Base(BaseType),
    /// A user-defined message, oneof, or enum type.
    User(UserType),
    /// An unsized list, ie `List<T>`.
    List(Box<Type>),
    /// A fixed-size list of `n` items, ie `Array<T, 3>`.
    Array(Box<Type>, usize),
    /// An associative array, ie `Map<K, V>`.
    Map(Box<Type>, Box<Type>),
    /// An optional value which may be absent, ie `Option<T>`.
    Option(Box<Type>),
}

/// Indicates whether a Message field or OneOf variant should be behind a pointer in the generated code.
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub enum Indirection {
    /// The field or variant may directly occupy its position in the parent.
    Direct,
    /// The field or variant should be placed behind a pointer.
    Indirect,
}

/// The basic well-known types supported by redfield.
#[derive(Clone, PartialEq, Eq, Copy, Debug, strum::FromRepr)]
#[repr(u16)]
pub enum BaseType {
    Bool = 0,
    U8 = 1,
    I8 = 2,
    U16 = 3,
    I16 = 4,
    U32 = 5,
    I32 = 6,
    U64 = 7,
    I64 = 8,
    String = 9,
    Bytes = 10,
    Null = 11,
    F32 = 12,
    F64 = 13,
}

impl<'de> Deserialize<'de> for BaseType {
    fn deserialize<D>(d: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let n: u16 = Deserialize::deserialize(d)?;
        BaseType::from_repr(n).ok_or_else(|| serde::de::Error::custom("unknown enum variant"))
    }
}

impl Serialize for BaseType {
    fn serialize<S>(&self, s: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        let n = *self as u16;
        u16::serialize(&n, s)
    }
}

/// A basic, compound, struct- or object-like user-defined type.
#[derive(Debug, Deserialize, Serialize)]
pub struct Message {
    pub name: Ident,
    /// A list of user-authored messages nested in this Message.
    pub messages: Vec<Message>,
    /// A list of user-authored oneofs nested in this Message.
    pub oneofs: Vec<OneOf>,
    /// A list of user-authored messages nested in this Message.
    pub enums: Vec<Enum>,
    /// This message's fields.
    pub fields: Vec<MessageField>,
}

/// A field embedded in a message definition.
#[derive(Debug, Deserialize, Serialize)]
pub struct MessageField {
    pub name: Ident,
    pub field_number: u16,
    #[serde(rename = "type")]
    pub type_: Type,
    /// Indicates whether generated data definitions should put this field behind a pointer.
    pub requires_indirection: bool,
}

enum MaybeResolvedDoc {
    Raw(parser::Document),
    Resolved(Document),
}

impl MaybeResolvedDoc {
    fn is_raw(&self) -> bool {
        matches!(self, MaybeResolvedDoc::Raw(_))
    }
}

fn resolve_deps(
    nodes: Vec<parser::Document>,
    filenames: &[CompactString],
    edges: &BTreeSet<(usize, usize)>,
) -> Result<Vec<Document>, Error> {
    let mut links: parser::Links = Default::default();
    let mut seen = Default::default();
    let mut nodes = nodes
        .into_iter()
        .map(|doc| MaybeResolvedDoc::Raw(doc))
        .collect::<Vec<_>>();
    resolve_deps_dfs(&mut nodes, filenames, edges, &mut seen, &mut links, 0)?;
    let docs = nodes
        .into_iter()
        .map(|doc| match doc {
            MaybeResolvedDoc::Raw(_) => panic!("internal error: failed to parse all documents"),
            MaybeResolvedDoc::Resolved(doc) => doc,
        })
        .collect();
    Ok(docs)
}

fn resolve_deps_dfs(
    nodes: &mut [MaybeResolvedDoc],
    filenames: &[CompactString],
    // dependency graph edges for documents
    edges: &BTreeSet<(usize, usize)>,
    seen: &mut HashSet<usize>,
    // dependency graph edges for types
    links: &mut parser::Links,
    from: usize,
) -> Result<(), Error> {
    if !seen.insert(from) {
        return Err(Error(Error_ {
            filename: filenames[from].to_string(),
            type_: ErrorType::ImportCycle,
        }));
    }
    // resolve all raw dependencies
    for (_, dep) in edges.range((from, 0)..(from + 1, 0)) {
        if nodes[*dep].is_raw() {
            resolve_deps_dfs(nodes, filenames, edges, seen, links, *dep)?;
        }
    }
    // all dependencies have been resolved, so self is ready to resolve
    let doc = match nodes[from] {
        MaybeResolvedDoc::Raw(ref mut doc) => std::mem::take(doc),
        MaybeResolvedDoc::Resolved(_) => panic!("processed raw document twice"),
    };
    // gather imported namespace items
    let mut imports: parser::Imports = Default::default();
    for (_, dep) in edges.range((from, 0)..(from + 1, 0)) {
        let mut tlds = HashMap::<CompactString, parser::DefinitionType>::new();
        let dep_doc = match nodes[*dep] {
            MaybeResolvedDoc::Raw(_) => panic!("unexpected raw doc"),
            MaybeResolvedDoc::Resolved(ref doc) => doc,
        };
        for msg in dep_doc.messages.iter() {
            tlds.insert(msg.name.0.clone(), parser::DefinitionType::Message);
        }
        for oneof in dep_doc.oneofs.iter() {
            tlds.insert(oneof.name.0.clone(), parser::DefinitionType::OneOf);
        }
        for enm in dep_doc.enums.iter() {
            tlds.insert(enm.name.0.clone(), parser::DefinitionType::Enum);
        }
        imports.insert(filenames[*dep].clone(), tlds);
        for imp in doc.imports.iter() {
            if let Some(ref alias) = imp.alias {
                let types = imports.remove(imp.name.as_str()).unwrap();
                imports.insert(alias.value.clone(), types);
            }
        }
    }
    let doc = parser::resolve_types(doc, imports, links).map_err(|e| {
        Error(Error_ {
            filename: filenames[from].to_string(),
            type_: ErrorType::Parse(e),
        })
    })?;
    nodes[from] = MaybeResolvedDoc::Resolved(doc);
    seen.remove(&from);
    Ok(())
}


#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn import_cycle_is_detected() {
        // imports_root -> imports_a -> imports_b -> imports_c -> imports_root
        static DOC_PATH: &str = "../documents/imports_root.rdf";
        assert!(parse_file(DOC_PATH).is_err());
    }

    #[test]
    fn imports_resolve_across_files() {
        static DOC_PATH: &str = "../documents/imports_pos_b.rdf";
        let (filenames, docs) = parse_file(DOC_PATH).unwrap();
        assert_eq!(filenames, vec!["imports_pos_b", "imports_pos_a"]);
        // the root document references types from the imported document
        let adopt = docs[0]
            .messages
            .iter()
            .find(|m| m.name.as_str() == "Adopt")
            .unwrap();
        for f in adopt.fields.iter() {
            match &f.type_ {
                Type::User(u) => {
                    assert_eq!(u.namespace.as_ref().unwrap().as_str(), "a");
                }
                Type::List(inner) | Type::Option(inner) => match inner.as_ref() {
                    Type::User(u) => {
                        assert_eq!(u.namespace.as_ref().unwrap().as_str(), "a");
                    }
                    t => panic!("expected user type inside container, got {:?}", t),
                },
                t => panic!("expected container or user type, got {:?}", t),
            }
        }
        // the procedure's output type resolves to the imported Owner message
        let svc = &docs[0].services[0];
        let output = svc.procedures[0].output.as_ref().unwrap();
        assert_eq!(output.namespace.as_ref().unwrap().as_str(), "a");
        assert_eq!(output.name.as_str(), "Owner");
    }

    #[test]
    fn testdata_corpus_parses() {
        // every fixture schema in testdata/ must parse and resolve
        let dir = std::path::Path::new("../testdata");
        for entry in std::fs::read_dir(dir).unwrap() {
            let main = entry.unwrap().path().join("main.rdf");
            if main.exists() {
                parse_file(main.to_str().unwrap())
                    .unwrap_or_else(|e| panic!("failed to parse {}: {}", main.display(), e));
            }
        }
    }

    #[test]
    fn container_types_parse() {
        static DOC: &str = r#"
            message Pet {
                name@1: string,
                age@2: Option<u8>,
            }
            message Owner {
                name@1: string,
                pets@2: List<Pet>,
                scores@3: Map<string, f64>,
                tags@4: Array<string, 4>,
                nickname@5: Option<string>,
                pet@6: Option<Pet>,
                data@7: Option<List<u8>>,
                matrix@8: Array<Array<u32, 2>, 3>,
                lookup@9: Map<u32, List<Option<bool>>>,
            }
        "#;
        let doc = crate::parser::document_from_str(DOC).unwrap();
        let owner = doc
            .messages
            .iter()
            .find(|m| m.name.as_str() == "Owner")
            .unwrap();
        let field = |n: &str| {
            owner
                .fields
                .iter()
                .find(|f| f.name.as_str() == n)
                .unwrap()
        };
        assert!(matches!(field("pets").type_, Type::List(_)));
        assert!(matches!(field("scores").type_, Type::Map(..)));
        match field("tags").type_ {
            Type::Array(_, 4) => {}
            ref t => panic!("expected Array<_, 4>, got {:?}", t),
        }
        assert!(matches!(field("nickname").type_, Type::Option(_)));
        match &field("pet").type_ {
            Type::Option(inner) => assert!(matches!(inner.as_ref(), Type::User(_))),
            t => panic!("expected Option<User>, got {:?}", t),
        }
        match &field("data").type_ {
            Type::Option(inner) => assert!(matches!(inner.as_ref(), Type::List(_))),
            t => panic!("expected Option<List>, got {:?}", t),
        }
        match &field("matrix").type_ {
            Type::Array(inner, 3) => match inner.as_ref() {
                Type::Array(_, 2) => {}
                t => panic!("expected Array<Array<_, 2>, 3>, got {:?}", t),
            },
            t => panic!("expected Array<_, 3>, got {:?}", t),
        }
        match &field("lookup").type_ {
            Type::Map(_, v) => match v.as_ref() {
                Type::List(inner) => assert!(matches!(inner.as_ref(), Type::Option(_))),
                t => panic!("expected Map<_, List<Option>>, got {:?}", t),
            },
            t => panic!("expected Map, got {:?}", t),
        }
    }

    #[test]
    fn recursive_types_get_indirection() {
        static DOC: &str = r#"
            message Node {
                value@1: u32,
                next@2: Option<Node>,
                children@3: List<Node>,
            }
        "#;
        let doc = crate::parser::document_from_str(DOC).unwrap();
        let node = &doc.messages[0];
        let field = |n: &str| node.fields.iter().find(|f| f.name.as_str() == n).unwrap();
        // `Option<Node>` is direct recursion and needs indirection;
        // `List<Node>` is already behind a heap pointer
        assert!(field("next").requires_indirection);
        assert!(!field("children").requires_indirection);
    }

    #[test]
    fn option_restrictions_are_enforced() {
        for (doc, why) in [
            ("message M { f@1: Option<Option<u8>>, }", "nested Option"),
            ("message M { f@1: Option<null>, }", "Option<null>"),
            ("oneof O { v@1: Option<u8>, }", "Option in oneof"),
            ("message M { f@1: Map<List<u8>, string>, }", "List as Map key"),
            ("message M { f@1: Map<M, string>, }", "message as Map key"),
        ] {
            assert!(
                crate::parser::document_from_str(doc).is_err(),
                "expected error for {}: {}",
                why,
                doc
            );
        }
    }

    #[test]
    fn blah() {
        #[derive(Debug, Deserialize)]
        struct X {
            ident: Ident,
        }
        static RAW: &str = r#"
            {
                "ident": "hellooo"
            }
        "#;
        let x: X = serde_json::from_str(RAW).unwrap();
        println!("{:?}", x);
    }
}
